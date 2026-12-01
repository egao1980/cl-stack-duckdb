(defpackage #:cl-stack-duckdb/arrow
  (:use #:cl)
  (:nicknames #:stack-duckdb-arrow)
  (:local-nicknames (#:ddb #:cl-stack-duckdb) (#:arrow #:arrow-protocol)
                    (#:buf #:buffer-protocol))
  (:export #:query-arrow
           #:with-query-arrow
           #:result-to-arrow
           #:map-result-batches
           #:do-arrow-batches
           #:*c-data*
           #:arrow-type-of
           #:duckdb-type-sql
           #:append-arrow-table
           ;; restarts of DUCKDB-PRECISION-LOSS (besides CONTINUE)
           #:split-nanos
           #:use-bigint))

(in-package #:cl-stack-duckdb/arrow)

;;; DuckDB results ⇄ arrow-protocol tables.
;;;
;;; - One record batch per DuckDB data chunk (≤ 2048 rows).
;;; - Fixed-width columns (integers, floats, DATE, TIME, TIMESTAMP*) are
;;;   copied straight from the chunk's vector memory into typed Arrow
;;;   storage (one memcpy, plus the validity mask), VARCHAR / BLOB bytes go
;;;   into the utf8 / binary buffer without Lisp strings, BOOLEAN is packed
;;;   from DuckDB's byte per value. Everything else (DECIMAL, HUGEINT, UUID,
;;;   ENUM, INTERVAL, nested) decodes through Lisp values. This is the
;;;   path for columns the Arrow C Data Interface (below) does not take,
;;;   and for every column with *C-DATA* NIL.
;;; - Temporal columns carry epoch units, as arrow-protocol expects:
;;;   DATE → date32 days, TIME → time64 µs, TIMESTAMP* → timestamp in its unit
;;;   (TIMESTAMPTZ as UTC). HUGEINT / UHUGEINT → decimal(38, 0), like DuckDB's
;;;   own Arrow export; ENUM and UUID → utf8; INTERVAL → struct
;;;   (months int32, days int32, micros int64).
;;; - Arrow → DuckDB: the Arrow C Data Interface; when DuckDB refuses a
;;;   schema, the appender for flat schemas and nested schemas (list,
;;;   struct, map) through a Parquet file written by arrow-protocol and
;;;   loaded with read_parquet.

(defun %type-kind (type) (ddb::type-keyword (ddb::%type-id type)))

(defun arrow-type-of (type)
  "Arrow type spec for a DuckDB logical TYPE (a foreign duckdb_logical_type)."
  (let ((kind (%type-kind type)))
    (case kind
      (:boolean :bool)
      (:tinyint :int8) (:smallint :int16) (:integer :int32) (:bigint :int64)
      (:utinyint :uint8) (:usmallint :uint16) (:uinteger :uint32) (:ubigint :uint64)
      ((:hugeint :uhugeint) '(:decimal 38 0))
      (:float :float32) (:double :float64)
      ((:varchar :enum :uuid) :utf8)
      (:blob :binary)
      (:decimal (list :decimal (ddb::%decimal-width type) (ddb::%decimal-scale type)))
      (:date :date32)
      (:time '(:time64 :us))
      (:time-ns '(:time64 :ns))
      (:timestamp '(:timestamp :us))
      (:timestamp-s '(:timestamp :s))
      (:timestamp-ms '(:timestamp :ms))
      (:timestamp-ns '(:timestamp :ns))
      (:timestamp-tz '(:timestamp :us "UTC"))
      (:timestamp-tz-ns '(:timestamp :ns "UTC"))
      (:interval '(:struct ("months" :int32) ("days" :int32) ("micros" :int64)))
      (:sqlnull :null)
      (:list (ddb::with-logical-type (child (ddb::%list-child-type type))
               (list :list (arrow-type-of child))))
      (:array (ddb::with-logical-type (child (ddb::%array-child-type type))
                (list :list (arrow-type-of child))))
      (:map (ddb::with-logical-type (k (ddb::%map-key-type type))
              (ddb::with-logical-type (v (ddb::%map-value-type type))
                (list :map (arrow-type-of k) (arrow-type-of v)))))
      (:struct (cons :struct
                     (loop for j below (ddb::%struct-child-count type)
                           collect (list (ddb::%take-string (ddb::%struct-child-name type j))
                                         (ddb::with-logical-type (c (ddb::%struct-child-type type j))
                                           (arrow-type-of c))))))
      (t (error 'ddb:duckdb-unsupported-type :type-name kind)))))

(defun %arrow-value (type v)
  "DuckDB-decoded V (with *TEMPORAL-FORMAT* :RAW) → the Arrow value for TYPE."
  (cond ((eq v :null) :null)
        ((eq (arrow:type-head type) :struct)
         (if (and (consp v) (keywordp (first v)))
             ;; INTERVAL plist → alist keyed like its struct fields
             (loop for (k x) on v by #'cddr collect (cons (string-downcase (symbol-name k)) x))
             v))
        (t v)))

(defun %little-endian-p ()
  (cffi:with-foreign-object (p :uint16)
    (setf (cffi:mem-ref p :uint16) 1)
    (= 1 (cffi:mem-ref p :uint8))))

(defvar *typed-copy* (%little-endian-p)
  "True when DuckDB vector memory may be copied into Arrow storage as is:
   both are little-endian only on a little-endian host. NIL decodes every
   column through Lisp values.")

(defun %direct-element-type (kind)
  "buffer-protocol element type of a DuckDB vector of KIND whose memory is
   the Arrow layout, or NIL."
  (case kind
    (:tinyint :i8) (:smallint :i16) (:integer :i32) (:bigint :i64)
    (:utinyint :u8) (:usmallint :u16) (:uinteger :u32) (:ubigint :u64)
    (:float :f32) (:double :f64)
    (:date :i32)
    ((:time :time-ns :timestamp :timestamp-s :timestamp-ms :timestamp-ns
      :timestamp-tz :timestamp-tz-ns)
     :i64)))

(defun %validity-octets (validity count)
  "DuckDB's uint64 validity words → (values octets-or-nil null-count).
   On a little-endian host the words' bytes are Arrow's LSB-first bitmap."
  (if (cffi:null-pointer-p validity)
      (values nil 0)
      (let* ((octets (buf:foreign-to-vector validity (ceiling count 8) :element-type :u8))
             (rest (mod count 8))
             (valid (+ (loop for k below (floor count 8) sum (logcount (aref octets k)))
                       (if (plusp rest)
                           (logcount (ldb (byte rest 0) (aref octets (floor count 8))))
                           0))))
        (if (= valid count)
            (values nil 0)
            (values octets (- count valid))))))

(defun %typed-column (vec kind arrow-type count)
  "ARROW-ARRAY of COUNT rows of DuckDB vector VEC, or NIL when KIND has no
   direct layout."
  (let ((data (ddb::%vector-data vec))
        (et (%direct-element-type kind)))
    (unless (or et (member kind '(:boolean :varchar :blob)))
      (return-from %typed-column nil))
    (multiple-value-bind (validity nulls) (%validity-octets (ddb::%vector-validity vec) count)
      (cond
        (et
         (arrow:make-typed-arrow-array arrow-type (buf:foreign-to-vector data count :element-type et)
                                       :validity validity :null-count nulls))
        ((eq kind :boolean)
         (let ((bits (make-array (ceiling count 8) :element-type '(unsigned-byte 8)
                                                   :initial-element 0)))
           (dotimes (i count)
             (unless (zerop (cffi:mem-aref data :uint8 i))
               (setf (aref bits (ash i -3)) (logior (aref bits (ash i -3)) (ash 1 (logand i 7))))))
           (arrow:make-typed-arrow-array arrow-type bits :length count
                                                         :validity validity :null-count nulls)))
        ((member kind '(:varchar :blob))
         (let ((octets (buf:make-octet-builder (* 16 (max 1 count))))
               (offsets (make-array (1+ count) :element-type '(signed-byte 32) :initial-element 0)))
           (dotimes (i count)
             (when (or (null validity) (logbitp (logand i 7) (aref validity (ash i -3))))
               (multiple-value-bind (ptr len) (ddb::%string-bytes data i)
                 (buf:builder-append-foreign octets ptr len)))
             (setf (aref offsets (1+ i)) (buf:builder-length octets)))
           (arrow:make-typed-arrow-array arrow-type (buf:builder-octets octets)
                                         :offsets offsets
                                         :validity validity :null-count nulls)))))))

(defun %boxed-column (chunk c arrow-type)
  ;; DuckDB's values as they are: HUGEINT is decimal(38, 0) but has up to 39 digits
  (let ((arrow:*check-decimal-precision* nil))
    (arrow:make-arrow-array
     arrow-type (map 'vector (lambda (v) (%arrow-value arrow-type v))
                     (ddb:chunk-column-values chunk c)))))

(defun %chunk-column (chunk c arrow-type)
  "Column C of CHUNK as an ARROW-ARRAY of ARROW-TYPE."
  (or (and *typed-copy*
           (let ((vec (ddb::%chunk-vector (ddb::%live chunk (ddb::%handle chunk) "chunk") c)))
             (ddb::with-logical-type (type (ddb::%vector-type vec))
               (%typed-column vec (%type-kind type) arrow-type (ddb:chunk-row-count chunk)))))
      (let ((ddb:*temporal-format* :raw))
        (%boxed-column chunk c arrow-type))))

;;; Arrow C Data Interface path (DuckDB C API 1.5.6). Each data chunk is
;;; converted by duckdb_data_chunk_to_arrow — DuckDB's ArrowAppender copies
;;; the chunk into Arrow buffers it owns (one copy, inside DuckDB) — and the
;;; result is imported with no copy in Lisp: fixed-width, BOOLEAN, VARCHAR
;;; and BLOB columns become arrow-arrays over DuckDB's buffers, freed by
;;; DuckDB's release once every column of the chunk is released. The data
;;; chunk itself is destroyed right after the conversion. DECIMAL and
;;; HUGEINT (decimal128 in DuckDB's export) are read from that buffer into
;;; their values (exact rationals, arrow-protocol 0.4.0). Other columns whose
;;; arrow-protocol storage is boxed (UUID, ENUM, INTERVAL, nested), or whose Arrow layout differs from what arrow-protocol stores
;;; (string views, large offsets under non-default DuckDB settings), take
;;; the copying path above.

(defvar *c-data* t
  "True: import fixed-width, BOOLEAN, VARCHAR and BLOB columns through the
   Arrow C Data Interface. NIL: copy every column from the vectors (2.0.1.2).")

(defun %check-error-data (err what)
  "Signal DUCKDB-ERROR for a duckdb_error_data ERR holding an error; free it."
  (unless (cffi:null-pointer-p err)
    (let ((message (when (ddb::%error-data-has-error err) (ddb::%error-data-message err))))
      (cffi:with-foreign-object (box :pointer)
        (setf (cffi:mem-ref box :pointer) err)
        (ddb::%destroy-error-data box))
      (when message
        (error 'ddb:duckdb-error :message (format nil "~a: ~a" what message))))))

(defun %error-message (err)
  "The message of duckdb_error_data ERR (freed), or NIL when it holds none."
  (handler-case (progn (%check-error-data err "") nil)
    (ddb:duckdb-error (c) (ddb:duckdb-error-message c))))

(defstruct (c-plan (:constructor %make-c-plan (options schema select)))
  options schema select)

(defun %typed-type-p (type)
  "TYPE has unboxed arrow-protocol storage (fixed-width, bool, utf8, binary)."
  (member (arrow:type-head (arrow:normalize-arrow-type type))
          '(:int8 :int16 :int32 :int64 :uint8 :uint16 :uint32 :uint64 :float32 :float64
            :date32 :date64 :time32 :time64 :timestamp :duration :bool :utf8 :binary)))

(defun %same-layout-p (format type)
  "DuckDB's Arrow FORMAT stores TYPE's values as arrow-protocol does
   (timestamps: the time zone is only a label)."
  (let ((ours (stack-arrow-c:type-to-format type)))
    (or (string= format ours)
        (and (eq (arrow:type-head type) :timestamp)
             (>= (length format) 4) (>= (length ours) 4)
             (string= format ours :end1 4 :end2 4)))))

(defun %c-data-column-p (child type)
  "DuckDB's exported column CHILD (a c-field) imports as arrow-protocol TYPE:
   typed storage over DuckDB's buffers, or decimals (decimal128 in DuckDB's
   export, decoded to their values)."
  (let ((layout (stack-arrow-c:c-field-layout child)))
    (and (null (stack-arrow-c:c-field-dictionary child))
         (if (eq (arrow:type-head type) :decimal)
             (eq layout :decimal)
             (and (%typed-type-p type) (member layout '(:fixed :bool :varlen))))
         (%same-layout-p (stack-arrow-c:type-to-format (stack-arrow-c:c-field-type child)) type))))

(defun %c-plan (result schema)
  "The C Data plan for RESULT whose arrow-protocol schema is SCHEMA, or NIL
   when no column takes that path."
  (when *c-data*
    (let* ((p (ddb::%result result))
           (n (ddb:result-column-count result))
           (fields (arrow:arrow-schema-fields schema))
           (options (ddb::%result-arrow-options p))
           (keep nil))
      (unwind-protect
           (cffi:with-foreign-objects ((types :pointer (max n 1)) (names :pointer (max n 1))
                                       (s '(:struct stack-arrow-c:c-arrow-schema)))
             (dotimes (i n)
               (setf (cffi:mem-aref types :pointer i) (ddb::%column-logical-type p i)
                     (cffi:mem-aref names :pointer i) (ddb::%column-name p i)))
             (let ((message (unwind-protect (%error-message (ddb::%to-arrow-schema options types names n s))
                              (dotimes (i n)
                                (cffi:with-foreign-object (box :pointer)
                                  (setf (cffi:mem-ref box :pointer) (cffi:mem-aref types :pointer i))
                                  (ddb::%destroy-logical-type box))))))
               (unless message
                 (let ((select (unwind-protect
                                    (let ((cf (stack-arrow-c:parse-c-schema s)))
                                      (loop for child in (stack-arrow-c:c-field-children cf)
                                            for f in fields
                                            for type = (arrow:arrow-field-type f)
                                            collect (%c-data-column-p child type)))
                                 (stack-arrow-c:release-c-struct s 'stack-arrow-c:c-arrow-schema))))
                   (when (some #'identity select)
                     (setf keep t)
                     (%make-c-plan options (stack-arrow-c:parse-c-schema schema) select))))))
        (unless keep
          (cffi:with-foreign-object (box :pointer)
            (setf (cffi:mem-ref box :pointer) options)
            (ddb::%destroy-arrow-options box)))))))

(defun %destroy-plan (plan)
  (when plan
    (cffi:with-foreign-object (box :pointer)
      (setf (cffi:mem-ref box :pointer) (c-plan-options plan))
      (ddb::%destroy-arrow-options box))))

(defun %c-columns (chunk plan)
  "CHUNK's selected columns imported over the C Data Interface (NIL for the rest)."
  (cffi:with-foreign-object (a '(:struct stack-arrow-c:c-arrow-array))
    (%check-error-data (ddb::%chunk-to-arrow (c-plan-options plan)
                                             (ddb::%live chunk (ddb::%handle chunk) "chunk") a)
                       "duckdb_data_chunk_to_arrow")
    (stack-arrow-c:import-arrow-columns a (c-plan-schema plan) :select (c-plan-select plan))))

(defun %chunk-batch (chunk schema plan storage)
  (let ((imported (if plan (%c-columns chunk plan) '())))
    (arrow:make-record-batch
     schema
     (loop for f in (arrow:arrow-schema-fields schema)
           for c from 0
           for col = (nth c imported)
           collect (cond ((null col) (%chunk-column chunk c (arrow:arrow-field-type f)))
                         ((eq storage :foreign) col)
                         (t (prog1 (arrow:copy-arrow-array col) (arrow:release-arrow col))))))))

(defun %result-schema (result)
  (arrow:make-arrow-schema
   (loop for n in (ddb:result-column-names result)
         for i from 0
         collect (arrow:make-arrow-field
                  :name n :type (ddb::with-logical-type
                                    (ty (ddb::%column-logical-type (ddb::%result result) i))
                                  (arrow-type-of ty))))))

(defun map-result-batches (function result &key (storage :foreign) (release t))
  "Call FUNCTION with one arrow-record-batch per remaining chunk of RESULT.
   STORAGE :FOREIGN (default): C Data columns share DuckDB's Arrow buffers
   (zero-copy in Lisp); with RELEASE (default) each batch is released when
   FUNCTION returns, so keep nothing from it (copy with ARROW:COPY-ARROW).
   STORAGE :LISP: Lisp vectors, nothing to release. Returns the schema."
  (let* ((schema (%result-schema result))
         (plan (%c-plan result schema)))
    (unwind-protect
         (ddb:do-chunks (chunk result)
           (let ((batch (%chunk-batch chunk schema plan storage)))
             (if (and release (eq storage :foreign))
                 (arrow:with-arrow-storage (b batch) (funcall function b))
                 (funcall function batch))))
      (%destroy-plan plan))
    schema))

(defmacro do-arrow-batches ((batch conn sql &optional params) &body body)
  "Run SQL on CONN and BODY once per result chunk, BATCH bound to a
   zero-copy arrow-record-batch released after BODY."
  (let ((r (gensym "RESULT")))
    `(ddb:with-result (,r (ddb:execute ,conn ,sql ,params))
       (map-result-batches (lambda (,batch) ,@body) ,r))))

(defun result-to-arrow (result &key (storage :lisp))
  "Read every remaining chunk of RESULT (a cl-stack-duckdb RESULT) into an
   arrow-table, one record batch per chunk. STORAGE :LISP (default): Lisp
   storage. :FOREIGN: zero-copy columns over DuckDB's Arrow buffers;
   release the table with ARROW:RELEASE-ARROW (WITH-QUERY-ARROW does)."
  (let ((batches '()))
    (let ((schema (map-result-batches (lambda (b) (push b batches)) result
                                      :storage storage :release nil)))
      (arrow:make-table schema :batches (nreverse batches)))))

(defun query-arrow (conn sql &optional params &key (storage :lisp))
  "Run SQL on CONN (a cl-stack-duckdb connection) and return an arrow-table
   (STORAGE as for RESULT-TO-ARROW)."
  (ddb:with-result (r (ddb:execute conn sql params))
    (result-to-arrow r :storage storage)))

(defmacro with-query-arrow ((var conn sql &optional params) &body body)
  "Bind VAR to the zero-copy arrow-table of SQL on CONN for BODY; release it
   (and DuckDB's Arrow buffers) when BODY exits."
  `(arrow:with-arrow-storage (,var (query-arrow ,conn ,sql ,params :storage :foreign))
     ,@body))

;;; Arrow → DuckDB

(defun duckdb-type-sql (type)
  "DuckDB column type text for an Arrow TYPE spec."
  (let* ((type (arrow:normalize-arrow-type type))
         (head (arrow:type-head type))
         (args (if (consp type) (rest type) nil)))
    (case head
      (:bool "BOOLEAN")
      (:int8 "TINYINT") (:int16 "SMALLINT") (:int32 "INTEGER") (:int64 "BIGINT")
      (:uint8 "UTINYINT") (:uint16 "USMALLINT") (:uint32 "UINTEGER") (:uint64 "UBIGINT")
      ((:float16 :float32) "FLOAT") (:float64 "DOUBLE")
      (:utf8 "VARCHAR") ((:binary :fixed-size-binary) "BLOB")
      (:decimal (cond ((<= (first args) 38) (format nil "DECIMAL(~d, ~d)" (first args) (second args)))
                      ;; DuckDB DECIMAL stops at 38 digits; wider integers fit HUGEINT
                      ((zerop (second args)) "HUGEINT")
                      (t (error 'ddb:duckdb-unsupported-type
                                :type-name (format nil "DECIMAL(~d, ~d)" (first args) (second args))))))
      ((:date32 :date64) "DATE")
      ((:time32 :time64) (if (eq (first args) :ns) "TIME_NS" "TIME"))
      (:timestamp (cond ((second args) (if (eq (first args) :ns) "TIMESTAMPTZ_NS" "TIMESTAMPTZ"))
                        (t (ecase (first args) (:s "TIMESTAMP_S") (:ms "TIMESTAMP_MS")
                             (:us "TIMESTAMP") (:ns "TIMESTAMP_NS")))))
      (:duration "INTERVAL")
      (:null "INTEGER")
      (:list (format nil "~a[]" (duckdb-type-sql (first args))))
      (:map (format nil "MAP(~a, ~a)" (duckdb-type-sql (first args)) (duckdb-type-sql (second args))))
      (:struct (format nil "STRUCT(~{~a~^, ~})"
                       (mapcar (lambda (f) (format nil "~a ~a" (%quote (arrow:arrow-field-name f))
                                                   (duckdb-type-sql (arrow:arrow-field-type f))))
                               args)))
      (t (error 'ddb:duckdb-unsupported-type :type-name head)))))

(defun %quote (name)
  (with-output-to-string (s)
    (write-char #\" s)
    (loop for c across name do (when (char= c #\") (write-char #\" s)) (write-char c s))
    (write-char #\" s)))

(defun %nested-p (type)
  (member (arrow:type-head (arrow:normalize-arrow-type type)) '(:list :struct :map)))

(defun %appender-value (type v)
  "Arrow value → what the appender takes (DuckDB casts text to the column type)."
  (if (eq v :null)
      :null
      (let ((type (arrow:normalize-arrow-type type)))
        (case (arrow:type-head type)
          (:bool (if v t :false))
          (:date32 (ddb::format-date v))
          (:date64 (ddb::format-date (floor v 86400000)))
          (:time32 (ddb::format-time-of-day (* v (ecase (second type) (:s 1000000) (:ms 1000)))))
          (:time64 (ddb::format-time-of-day (if (eq (second type) :ns) (floor v 1000) v)))
          (:timestamp
           (ddb::format-timestamp (ecase (second type)
                                    (:s (* v 1000000)) (:ms (* v 1000)) (:us v) (:ns (floor v 1000)))
                                  (and (third type) "+00")))
          (:duration (format nil "~d microseconds"
                             (ecase (second type) (:s (* v 1000000)) (:ms (* v 1000)) (:us v) (:ns (floor v 1000)))))
          (t v)))))

;;; Arrow → DuckDB over the C Data Interface: export each batch (zero-copy
;;; for foreign / static buffers; Lisp vectors are copied once per batch into
;;; aligned foreign memory and every vector-size slice shares that copy),
;;; duckdb_data_chunk_from_arrow (DuckDB takes the ArrowArray over and
;;; references fixed-width buffers in place), duckdb_append_data_chunk
;;; (DuckDB copies into the table). DuckDB releases each slice when its chunk
;;; is destroyed.

(defun %exportable-batch (batch)
  "BATCH with each Lisp-stored typed column copied once into aligned foreign
   memory (boxed and foreign columns as they are), and the columns copied."
  (let ((copies '()))
    (values (arrow:make-record-batch
             (arrow:arrow-record-batch-schema batch)
             (mapcar (lambda (col)
                       (if (and (arrow:arrow-array-typed-p col) (not (arrow:arrow-array-foreign-p col)))
                           (let ((copy (arrow:copy-arrow-array col :storage :foreign)))
                             (push copy copies)
                             copy)
                           col))
                     (arrow:arrow-record-batch-columns batch)))
            copies)))

(defun %append-slice (conn converted appender batch start n)
  "Append BATCH's rows [START, START + N); NIL and DuckDB's message when it refused them."
  (cffi:with-foreign-objects ((a '(:struct stack-arrow-c:c-arrow-array)) (out :pointer))
    (stack-arrow-c:export-record-batch batch a :start start :length n)
    (let ((message (%error-message (ddb::%chunk-from-arrow (ddb::%handle conn) a converted out))))
      ;; Refused before DuckDB took the array over: it is still ours.
      (stack-arrow-c:release-c-struct a 'stack-arrow-c:c-arrow-array)
      (if message
          (values nil message)
          (let ((chunk (cffi:mem-ref out :pointer)))
            (unwind-protect
                 (if (= ddb::+success+ (ddb::%append-data-chunk (ddb::%handle appender) chunk))
                     t
                     (values nil (or (ddb::%appender-error (ddb::%handle appender))
                                     "duckdb_append_data_chunk failed")))
              (cffi:with-foreign-object (box :pointer)
                (setf (cffi:mem-ref box :pointer) chunk)
                (ddb::%destroy-chunk box))))))))

(defun %append-c-data (conn table-name table)
  "Append TABLE over the C Data Interface. NIL (nothing appended) when
   DuckDB refuses its schema or its first chunk; signals DUCKDB-APPENDER-ERROR
   when a later chunk fails."
  (let ((schema (arrow:arrow-table-schema table))
        (h (ddb::%live conn (ddb::%handle conn) "connection")))
    (cffi:with-foreign-objects ((s '(:struct stack-arrow-c:c-arrow-schema)) (conv :pointer))
      (stack-arrow-c:export-arrow-schema schema s)
      (let ((message (unwind-protect (%error-message (ddb::%schema-from-arrow h s conv))
                       (stack-arrow-c:release-c-struct s 'stack-arrow-c:c-arrow-schema))))
        (when message
          (return-from %append-c-data nil)))
      (unwind-protect
           (let ((size (ddb::%vector-size))
                 (appended 0))
             (block append
               (ddb:with-appender (app conn table-name)
                 (dolist (batch (arrow:arrow-table-batches table))
                   (multiple-value-bind (exportable copies) (%exportable-batch batch)
                     (unwind-protect
                          (loop with n = (arrow:arrow-record-batch-length batch)
                                for start from 0 below n by size
                                for len = (min size (- n start))
                                do (multiple-value-bind (ok message)
                                       (%append-slice conn (cffi:mem-ref conv :pointer) app exportable start len)
                                     (cond (ok (incf appended len))
                                           ((zerop appended) (return-from append nil))
                                           (t (error 'ddb:duckdb-appender-error
                                                     :message (format nil "appending Arrow rows to ~a: ~a"
                                                                      table-name message))))))
                       (arrow:release-arrow copies)))))
               t))
        (ddb::%destroy-converted-schema conv)))))

(defun append-arrow-table (conn table-name table &key create (via :auto) (duration-ns :error))
  "Load arrow-table TABLE into DuckDB table TABLE-NAME on CONN.
   CREATE makes the table from TABLE's schema first; when the append fails,
   that table is dropped again. VIA is :C-DATA (the Arrow C Data Interface:
   no per-value work, zero-copy for foreign / static buffers), :APPENDER (row
   by row, flat schemas), :PARQUET (any schema: arrow-protocol writes a
   Parquet file, DuckDB reads it) or :AUTO (C Data, else the appender, or
   Parquet when a column is nested, if DuckDB refuses the schema or the first
   rows). Returns the row count.
   DURATION-NS says how a top-level (:duration :ns) column is stored, since
   DuckDB's INTERVAL counts microseconds: :ERROR (the default) signals
   DUCKDB-PRECISION-LOSS when a value is not a whole number of microseconds,
   with the restarts below; :TRUNCATE stores INTERVAL, cut to microseconds;
   :SPLIT stores INTERVAL plus a SMALLINT column <name>_nanos with the
   nanoseconds past the microsecond (0-999); :BIGINT stores BIGINT
   nanoseconds."
  (let* ((table (%store-durations table duration-ns))
         (schema (arrow:arrow-table-schema table))
         (fields (arrow:arrow-schema-fields schema))
         (fallback (if (some (lambda (f) (%nested-p (arrow:arrow-field-type f))) fields)
                       :parquet :appender))
         (created nil)
         (done nil))
    (unwind-protect
         (progn
           (when create
             (ddb:destroy-result
              (ddb:query conn (format nil "CREATE TABLE ~a (~{~a~^, ~})" (%quote table-name)
                                      (mapcar (lambda (f) (format nil "~a ~a" (%quote (arrow:arrow-field-name f))
                                                                  (duckdb-type-sql (arrow:arrow-field-type f))))
                                              fields))))
             (setf created t))
           (%append-table conn table-name table fields via fallback)
           (setf done t))
      ;; #7: a table CREATE made is dropped when the append fails, so a
      ;; refused schema leaves nothing behind
      (when (and created (not done))
        (ignore-errors
         (ddb:destroy-result
          (ddb:query conn (format nil "DROP TABLE IF EXISTS ~a" (%quote table-name)))))))
    (arrow:arrow-table-num-rows table)))

;;; #7: DuckDB has no nanosecond INTERVAL; its own Arrow scan cuts
;;; duration[ns] to microseconds without a word.

(defun %duration-ns-p (field)
  (equal (arrow:normalize-arrow-type (arrow:arrow-field-type field)) '(:duration :ns)))

(defun %sub-microsecond-value (column)
  "The first value of COLUMN that is not a whole number of microseconds, or NIL."
  (dotimes (j (arrow:arrow-array-length column))
    (let ((v (arrow:array-ref column j)))
      (when (and (integerp v) (/= 0 (mod v 1000)))
        (return v)))))

(defun %duration-mode (field column mode)
  "How FIELD's COLUMN is stored: :TRUNCATE, :SPLIT or :BIGINT. With MODE
   :ERROR, signals DUCKDB-PRECISION-LOSS when a value would lose nanoseconds,
   with restarts CONTINUE (truncate), SPLIT and USE-BIGINT."
  (if (not (eq mode :error))
      (progn (check-type mode (member :truncate :split :bigint)) mode)
      (let ((v (%sub-microsecond-value column)))
        (if (null v)
            :truncate
            (restart-case (error 'ddb:duckdb-precision-loss
                                 :column (arrow:arrow-field-name field) :value v)
              (continue ()
                :report "Store INTERVAL, cut to microseconds"
                :truncate)
              (split-nanos ()
                :report "Store INTERVAL plus a <name>_nanos column with the rest"
                :split)
              (use-bigint ()
                :report "Store BIGINT nanoseconds"
                :bigint))))))

(defun %store-durations (table mode)
  "TABLE with each (:duration :ns) column in the shape it is stored in: as
   is (:truncate), as (:duration :us) plus an :int16 <name>_nanos column
   (:split), or as :int64 (:bigint)."
  (let ((fields (arrow:arrow-schema-fields (arrow:arrow-table-schema table))))
    (if (notany #'%duration-ns-p fields)
        table
        (let* ((batch (arrow:combine-batches table))
               (out-fields '())
               (out-columns '()))
          (loop for f in fields
                for col in (arrow:arrow-record-batch-columns batch)
                do (flet ((add (field column) (push field out-fields) (push column out-columns))
                          (vals (fn) (loop for j below (arrow:arrow-array-length col)
                                           collect (let ((v (arrow:array-ref col j)))
                                                     (if (eq v :null) v (funcall fn v))))))
                     (if (not (%duration-ns-p f))
                         (add f col)
                         (ecase (%duration-mode f col mode)
                           (:truncate (add f col))
                           (:bigint
                            (add (arrow:make-arrow-field :name (arrow:arrow-field-name f) :type :int64
                                                         :nullable (arrow:arrow-field-nullable f))
                                 (arrow:make-arrow-array :int64 (vals #'identity))))
                           (:split
                            (add (arrow:make-arrow-field :name (arrow:arrow-field-name f)
                                                         :type '(:duration :us)
                                                         :nullable (arrow:arrow-field-nullable f))
                                 (arrow:make-arrow-array '(:duration :us)
                                                         (vals (lambda (v) (floor v 1000)))))
                            (add (arrow:make-arrow-field
                                  :name (format nil "~a_nanos" (arrow:arrow-field-name f))
                                  :type :int16 :nullable (arrow:arrow-field-nullable f))
                                 (arrow:make-arrow-array :int16 (vals (lambda (v) (mod v 1000))))))))))
          (arrow:make-table (arrow:make-arrow-schema (nreverse out-fields))
                            :columns (nreverse out-columns))))))

(defun %append-table (conn table-name table fields via fallback)
  "Append TABLE to TABLE-NAME by VIA (see APPEND-ARROW-TABLE)."
  (progn
    (when (eq via :auto)
      (setf via (if (%append-c-data conn table-name table) :done fallback)))
    (when (and (eq via :c-data) (not (%append-c-data conn table-name table)))
      (error 'ddb:duckdb-appender-error
             :message (format nil "DuckDB refused the Arrow schema or rows for ~a" table-name)))
    (ecase via
      ((:done :c-data))
      (:appender
       (ddb:with-appender (a conn table-name)
         (dolist (batch (arrow:arrow-table-batches table))
           (let ((columns (arrow:arrow-record-batch-columns batch)))
             (dotimes (i (arrow:arrow-record-batch-length batch))
               (ddb:append-row a (loop for col in columns for f in fields
                                       collect (%appender-value (arrow:arrow-field-type f)
                                                                (arrow:array-ref col i)))))))))
      (:parquet
       (let ((path (uiop:native-namestring
                    (uiop:tmpize-pathname (merge-pathnames "cl-stack-duckdb-arrow.parquet"
                                                           (uiop:temporary-directory))))))
         (unwind-protect
              (progn
                (with-open-file (out path :direction :output :element-type '(unsigned-byte 8)
                                          :if-exists :supersede)
                  (write-sequence (arrow:encode table :format :parquet) out))
                (ddb:destroy-result
                 (ddb:query conn (format nil "INSERT INTO ~a SELECT * FROM read_parquet('~a')"
                                         (%quote table-name) (substitute-quote path)))))
           (uiop:delete-file-if-exists path)))))))

(defun substitute-quote (s)
  (with-output-to-string (o)
    (loop for c across s do (when (char= c #\') (write-char #\' o)) (write-char c o))))
