(in-package #:cl-stack-duckdb)

;;; Vector → Lisp values. NULL is :NULL; BOOLEAN false is NIL (arrow-protocol
;;; convention). Values are boxed into simple-vectors for now; typed,
;;; zero-copy columns are egao1980/arrow-protocol#8.

(defvar *temporal-format* :iso
  ":ISO renders DATE / TIME / TIMESTAMP* as strings (\"2024-01-31\",
   \"2024-01-31 12:34:56.123456\", TIMESTAMPTZ in UTC with \"+00\").
   :RAW returns the stored integer: days, or micro / milli / nano / seconds.")

(defparameter *type-names*
  #(:invalid :boolean :tinyint :smallint :integer :bigint :utinyint :usmallint
    :uinteger :ubigint :float :double :timestamp :date :time :interval :hugeint
    :varchar :blob :decimal :timestamp-s :timestamp-ms :timestamp-ns :enum :list
    :struct :map :uuid :union :bit :time-tz :timestamp-tz :uhugeint :array :any
    :bignum :sqlnull :string-literal :integer-literal :time-ns :geometry :variant
    :timestamp-tz-ns)
  "duckdb_type values by id.")

(defun type-keyword (id)
  (if (< -1 id (length *type-names*)) (aref *type-names* id) :invalid))

(defmacro with-logical-type ((var form) &body body)
  "Bind VAR to the logical type FORM returns; destroy it on exit."
  (let ((box (gensym "BOX")))
    `(let ((,var ,form))
       (unwind-protect (progn ,@body)
         (cffi:with-foreign-object (,box :pointer)
           (setf (cffi:mem-ref ,box :pointer) ,var)
           (%destroy-logical-type ,box))))))

(defun %take-string (ptr)
  "Lisp string from a duckdb-allocated C string; frees it."
  (unwind-protect (cffi:foreign-string-to-lisp ptr :encoding :utf-8)
    (%free ptr)))

;;; Calendar (proleptic Gregorian, Hinnant's civil_from_days)

(defun civil-from-days (z)
  (let* ((z (+ z 719468))
         (era (floor z 146097))
         (doe (- z (* era 146097)))
         (yoe (floor (- doe (floor doe 1460) (- (floor doe 36524)) (floor doe 146096)) 365))
         (y (+ yoe (* era 400)))
         (doy (- doe (- (+ (* 365 yoe) (floor yoe 4)) (floor yoe 100))))
         (mp (floor (+ (* 5 doy) 2) 153))
         (d (1+ (- doy (floor (+ (* 153 mp) 2) 5))))
         (m (if (< mp 10) (+ mp 3) (- mp 9))))
    (values (if (<= m 2) (1+ y) y) m d)))

(defun format-date (days)
  (multiple-value-bind (y m d) (civil-from-days days)
    (format nil "~:[~;-~]~4,'0d-~2,'0d-~2,'0d" (minusp y) (abs y) m d)))

(defun format-time-of-day (micros)
  (multiple-value-bind (secs us) (floor micros 1000000)
    (multiple-value-bind (mins s) (floor secs 60)
      (multiple-value-bind (h mi) (floor mins 60)
        (format nil "~2,'0d:~2,'0d:~2,'0d~:[~;.~:*~6,'0d~]" h mi s (and (plusp us) us))))))

(defun format-timestamp (micros &optional zone)
  (multiple-value-bind (days us) (floor micros 86400000000)
    (format nil "~a ~a~@[~a~]" (format-date days) (format-time-of-day us) zone)))

(defconstant +int64-max+ (1- (ash 1 63)))
(defconstant +int64-min+ (- (ash 1 63)))
(defconstant +int32-max+ (1- (ash 1 31)))

(defun temporal (kind raw)
  (if (eq *temporal-format* :raw)
      raw
      (ecase kind
        (:date (cond ((= raw +int32-max+) "infinity")
                     ((= raw (- +int32-max+)) "-infinity")
                     (t (format-date raw))))
        (:time (format-time-of-day raw))
        (:time-ns (format-time-of-day (floor raw 1000)))
        ((:timestamp :timestamp-tz :timestamp-s :timestamp-ms :timestamp-ns :timestamp-tz-ns)
         (cond ((= raw +int64-max+) "infinity")
               ((= raw (- +int64-max+)) "-infinity")
               (t (let ((micros (case kind
                                  (:timestamp-s (* raw 1000000))
                                  (:timestamp-ms (* raw 1000))
                                  ((:timestamp-ns :timestamp-tz-ns) (floor raw 1000))
                                  (t raw))))
                    (format-timestamp micros (and (member kind '(:timestamp-tz :timestamp-tz-ns))
                                                  "+00")))))))))

;;; Scalars

(defun %hugeint (data i)
  (+ (cffi:mem-aref data :uint64 (* 2 i))
     (ash (cffi:mem-aref data :int64 (1+ (* 2 i))) 64)))

(defun %uhugeint (data i)
  (+ (cffi:mem-aref data :uint64 (* 2 i))
     (ash (cffi:mem-aref data :uint64 (1+ (* 2 i))) 64)))

(defun format-uuid (hugeint)
  (let ((bits (ldb (byte 128 0) (logxor hugeint (ash 1 127)))))
    (format nil "~(~8,'0x-~4,'0x-~4,'0x-~4,'0x-~12,'0x~)"
            (ldb (byte 32 96) bits) (ldb (byte 16 80) bits) (ldb (byte 16 64) bits)
            (ldb (byte 16 48) bits) (ldb (byte 48 0) bits))))

(defun %string-bytes (data i)
  "(values pointer length) of the duckdb_string_t at row I."
  (let* ((base (cffi:inc-pointer data (* 16 i)))
         (len (cffi:mem-ref base :uint32)))
    (values (if (<= len 12)
                (cffi:inc-pointer base 4)
                (cffi:mem-ref base :pointer 8))
            len)))

(defun %varchar (data i)
  (multiple-value-bind (ptr len) (%string-bytes data i)
    (cffi:foreign-string-to-lisp ptr :count len :encoding :utf-8)))

(defun %blob (data i)
  (multiple-value-bind (ptr len) (%string-bytes data i)
    (let ((out (make-array len :element-type '(unsigned-byte 8))))
      (dotimes (k len out)
        (setf (aref out k) (cffi:mem-aref ptr :uint8 k))))))

(defun %integer-reader (internal-id)
  "Reader (data i) → integer for an integer duckdb_type id."
  (ecase (type-keyword internal-id)
    (:tinyint (lambda (d i) (cffi:mem-aref d :int8 i)))
    (:smallint (lambda (d i) (cffi:mem-aref d :int16 i)))
    (:integer (lambda (d i) (cffi:mem-aref d :int32 i)))
    (:bigint (lambda (d i) (cffi:mem-aref d :int64 i)))
    (:hugeint #'%hugeint)
    (:utinyint (lambda (d i) (cffi:mem-aref d :uint8 i)))
    (:usmallint (lambda (d i) (cffi:mem-aref d :uint16 i)))
    (:uinteger (lambda (d i) (cffi:mem-aref d :uint32 i)))))

;;; Vectors

(defun %valid-p (validity row)
  (or (cffi:null-pointer-p validity)
      (logbitp (mod row 64) (cffi:mem-aref validity :uint64 (floor row 64)))))

(defun decode-vector (vec type start count)
  "Simple-vector of COUNT values of VEC (logical TYPE) from row START."
  (let* ((kind (type-keyword (%type-id type)))
         (out (make-array count :initial-element :null)))
    (when (eq kind :sqlnull)
      (return-from decode-vector out))
    (let ((data (%vector-data vec))
          (validity (%vector-validity vec)))
      (flet ((fill-with (reader)
               (dotimes (k count out)
                 (let ((row (+ start k)))
                   (when (%valid-p validity row)
                     (setf (svref out k) (funcall reader data row)))))))
        (case kind
          (:boolean (fill-with (lambda (d i) (/= 0 (cffi:mem-aref d :uint8 i)))))
          ((:tinyint :smallint :integer :bigint :hugeint :utinyint :usmallint :uinteger)
           (fill-with (%integer-reader (position kind *type-names*))))
          (:ubigint (fill-with (lambda (d i) (cffi:mem-aref d :uint64 i))))
          (:uhugeint (fill-with #'%uhugeint))
          (:float (fill-with (lambda (d i) (cffi:mem-aref d :float i))))
          (:double (fill-with (lambda (d i) (cffi:mem-aref d :double i))))
          (:varchar (fill-with #'%varchar))
          (:blob (fill-with #'%blob))
          (:uuid (fill-with (lambda (d i) (format-uuid (%hugeint d i)))))
          (:date (fill-with (lambda (d i) (temporal :date (cffi:mem-aref d :int32 i)))))
          ((:time :time-ns :timestamp :timestamp-tz :timestamp-s :timestamp-ms :timestamp-ns
            :timestamp-tz-ns)
           (fill-with (lambda (d i) (temporal kind (cffi:mem-aref d :int64 i)))))
          (:interval
           (fill-with (lambda (d i)
                        (let ((p (cffi:inc-pointer d (* 16 i))))
                          (list :months (cffi:mem-ref p :int32)
                                :days (cffi:mem-ref p :int32 4)
                                :micros (cffi:mem-ref p :int64 8))))))
          (:decimal
           (let ((read (%integer-reader (%decimal-internal-type type)))
                 (scale (expt 10 (%decimal-scale type))))
             (fill-with (lambda (d i) (/ (funcall read d i) scale)))))
          (:enum
           (let ((read (%integer-reader (%enum-internal-type type)))
                 (names (make-hash-table)))
             (fill-with (lambda (d i)
                          (let ((index (funcall read d i)))
                            (or (gethash index names)
                                (setf (gethash index names)
                                      (%take-string (%enum-dictionary-value type index)))))))))
          ((:list :map) (decode-list vec type kind data validity start count out))
          (:array (decode-array vec type validity start count out))
          (:struct (decode-struct vec type validity start count out))
          (t (restart-case (error 'duckdb-unsupported-type :type-name kind)
               (use-value (value)
                 :report "Use a value for every row of this column."
                 :interactive (lambda () (list (eval (read))))
                 (fill out value)))))))))

(defun decode-list (vec type kind data validity start count out)
  (with-logical-type (child-type (%list-child-type type))
    (let* ((child (%list-child vec))
           (values (decode-vector child child-type 0 (%list-size vec))))
      (dotimes (k count out)
        (let ((row (+ start k)))
          (when (%valid-p validity row)
            (let* ((offset (cffi:mem-aref data :uint64 (* 2 row)))
                   (len (cffi:mem-aref data :uint64 (1+ (* 2 row))))
                   (items (coerce (subseq values offset (+ offset len)) 'list)))
              (setf (svref out k)
                    (if (eq kind :map)
                        ;; MAP = LIST<STRUCT<key, value>>: entries decode as alists.
                        (mapcar (lambda (entry) (cons (cdr (first entry)) (cdr (second entry))))
                                items)
                        items)))))))))

(defun decode-array (vec type validity start count out)
  (let ((size (%array-size type)))
    (with-logical-type (child-type (%array-child-type type))
      (let ((values (decode-vector (%array-child vec) child-type (* start size) (* count size))))
        (dotimes (k count out)
          (when (%valid-p validity (+ start k))
            (setf (svref out k)
                  (coerce (subseq values (* k size) (* (1+ k) size)) 'list))))))))

(defun decode-struct (vec type validity start count out)
  "Rows as alists (field-name . value), fields in declaration order."
  (let* ((n (%struct-child-count type))
         (names (loop for j below n collect (%take-string (%struct-child-name type j))))
         (columns (loop for j below n
                        collect (with-logical-type (child-type (%struct-child-type type j))
                                  (decode-vector (%struct-child vec j) child-type start count)))))
    (dotimes (k count out)
      (when (%valid-p validity (+ start k))
        (setf (svref out k)
              (loop for name in names
                    for column in columns
                    collect (cons name (svref column k))))))))
