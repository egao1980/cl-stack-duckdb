(defpackage #:cl-stack-duckdb/arrow
  (:use #:cl)
  (:nicknames #:stack-duckdb-arrow)
  (:local-nicknames (#:ddb #:cl-stack-duckdb) (#:arrow #:arrow-protocol))
  (:export #:query-arrow
           #:result-to-arrow
           #:arrow-type-of
           #:duckdb-type-sql
           #:append-arrow-table))

(in-package #:cl-stack-duckdb/arrow)

;;; DuckDB results ⇄ arrow-protocol tables.
;;;
;;; - One record batch per DuckDB data chunk (≤ 2048 rows).
;;; - Values are copied (and boxed): zero-copy is egao1980/arrow-protocol#8.
;;; - Temporal columns carry epoch units, as arrow-protocol expects:
;;;   DATE → date32 days, TIME → time64 µs, TIMESTAMP* → timestamp in its unit
;;;   (TIMESTAMPTZ as UTC). HUGEINT / UHUGEINT → decimal(38, 0), like DuckDB's
;;;   own Arrow export; ENUM and UUID → utf8; INTERVAL → struct
;;;   (months int32, days int32, micros int64).
;;; - Arrow → DuckDB: the appender for flat schemas; nested schemas (list,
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

(defun result-to-arrow (result)
  "Read every remaining chunk of RESULT (a cl-stack-duckdb RESULT) into an arrow-table."
  (let* ((names (ddb:result-column-names result))
         (types (loop for i below (ddb:result-column-count result)
                      collect (ddb::with-logical-type
                                  (ty (ddb::%column-logical-type (ddb::%result result) i))
                                (arrow-type-of ty))))
         (schema (arrow:make-arrow-schema
                  (mapcar (lambda (n ty) (arrow:make-arrow-field :name n :type ty)) names types)))
         (batches '()))
    (let ((ddb:*temporal-format* :raw))
      (ddb:do-chunks (chunk result)
        (push (arrow:make-record-batch
               schema
               (loop for c from 0 for ty in types
                     collect (arrow:make-arrow-array
                              ty (map 'vector (lambda (v) (%arrow-value ty v))
                                      (ddb:chunk-column-values chunk c)))))
              batches)))
    (arrow:make-table schema :batches (nreverse batches))))

(defun query-arrow (conn sql &optional params)
  "Run SQL on CONN (a cl-stack-duckdb connection) and return an arrow-table."
  (ddb:with-result (r (ddb:execute conn sql params))
    (result-to-arrow r)))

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
      (:decimal (if (> (first args) 38) "HUGEINT" (format nil "DECIMAL(~d, ~d)" (first args) (second args))))
      ((:date32 :date64) "DATE")
      ((:time32 :time64) "TIME")
      (:timestamp (cond ((second args) "TIMESTAMPTZ")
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

(defun append-arrow-table (conn table-name table &key create (via :auto))
  "Load arrow-table TABLE into DuckDB table TABLE-NAME on CONN.
   CREATE makes the table from TABLE's schema first. VIA is :APPENDER (flat
   schemas), :PARQUET (any schema: arrow-protocol writes a Parquet file,
   DuckDB reads it) or :AUTO (Parquet when a column is nested). Returns the
   row count."
  (let* ((schema (arrow:arrow-table-schema table))
         (fields (arrow:arrow-schema-fields schema))
         (via (if (eq via :auto)
                  (if (some (lambda (f) (%nested-p (arrow:arrow-field-type f))) fields) :parquet :appender)
                  via)))
    (when create
      (ddb:destroy-result
       (ddb:query conn (format nil "CREATE TABLE ~a (~{~a~^, ~})" (%quote table-name)
                               (mapcar (lambda (f) (format nil "~a ~a" (%quote (arrow:arrow-field-name f))
                                                           (duckdb-type-sql (arrow:arrow-field-type f))))
                                       fields)))))
    (ecase via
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
           (uiop:delete-file-if-exists path)))))
    (arrow:arrow-table-num-rows table)))

(defun substitute-quote (s)
  (with-output-to-string (o)
    (loop for c across s do (when (char= c #\') (write-char #\' o)) (write-char c o))))
