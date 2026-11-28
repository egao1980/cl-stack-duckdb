(in-package #:cl-stack-duckdb)

;;; Handles are explicit: close what you open (WITH-* macros do it). Closing
;;; is idempotent. Objects are not thread-safe; use one connection per thread.

(defun %live (object handle what)
  (if (or (null handle) (cffi:null-pointer-p handle))
      (error 'duckdb-error :message (format nil "~a ~a is closed" what object))
      handle))

(defmacro %with-utf8 ((ptr len string) &body body)
  `(cffi:with-foreign-string ((,ptr ,len) ,string :encoding :utf-8 :null-terminated-p t)
     (let ((,len (1- ,len)))
       (declare (ignorable ,len))
       ,@body)))

;;; Database

(defclass database ()
  ((handle :initarg :handle :accessor %handle)
   (path :initarg :path :reader database-path)))

(defmethod print-object ((db database) stream)
  (print-unreadable-object (db stream :type t :identity t)
    (format stream "~a~:[ (closed)~;~]" (database-path db) (%handle db))))

(defun open-database (&key (path ":memory:") config)
  "Open a DuckDB database. PATH is a file, or \":memory:\" (default).
   CONFIG is a plist or alist of DuckDB options, e.g. (:threads \"4\" :access_mode \"READ_ONLY\")."
  (let ((path (if (pathnamep path) (uiop:native-namestring path) path))
        (options (cond ((and (consp config) (consp (first config)))
                        (mapcar (lambda (c) (list (car c) (cdr c))) config))
                       (t (loop for (k v) on config by #'cddr collect (list k v))))))
    (cffi:with-foreign-objects ((db-out :pointer) (cfg-out :pointer) (err-out :pointer))
      (setf (cffi:mem-ref err-out :pointer) (cffi:null-pointer))
      (unless (= +success+ (%create-config cfg-out))
        (error 'duckdb-open-error :message "duckdb_create_config failed"))
      (unwind-protect
           (let ((cfg (cffi:mem-ref cfg-out :pointer)))
             (loop for (name value) in options
                   for n = (string-downcase (string name))
                   for v = (princ-to-string value)
                   unless (= +success+ (%set-config cfg n v))
                     do (error 'duckdb-open-error
                               :error-type :settings
                               :message (format nil "invalid config option ~a = ~a" n v)))
             (unless (= +success+ (%open-ext path db-out cfg err-out))
               (let ((err (cffi:mem-ref err-out :pointer)))
                 (error 'duckdb-open-error
                        :message (if (cffi:null-pointer-p err)
                                     (format nil "cannot open ~a" path)
                                     (%take-string err)))))
             (make-instance 'database :handle (cffi:mem-ref db-out :pointer) :path path))
        (%destroy-config cfg-out)))))

(defun close-database (db)
  (let ((h (%handle db)))
    (when h
      (setf (%handle db) nil)
      (cffi:with-foreign-object (box :pointer)
        (setf (cffi:mem-ref box :pointer) h)
        (%close box))))
  (values))

(defmacro with-database ((var &rest open-args) &body body)
  `(let ((,var (open-database ,@open-args)))
     (unwind-protect (progn ,@body)
       (close-database ,var))))

;;; Connection

(defclass connection ()
  ((handle :initarg :handle :accessor %handle)
   (database :initarg :database :reader connection-database)))

(defun open-connection (db)
  (cffi:with-foreign-object (out :pointer)
    (unless (= +success+ (%connect (%live db (%handle db) "database") out))
      (error 'duckdb-open-error :error-type :connection :message "duckdb_connect failed"))
    (make-instance 'connection :handle (cffi:mem-ref out :pointer) :database db)))

(defun close-connection (conn)
  (let ((h (%handle conn)))
    (when h
      (setf (%handle conn) nil)
      (cffi:with-foreign-object (box :pointer)
        (setf (cffi:mem-ref box :pointer) h)
        (%disconnect box))))
  (values))

(defmacro with-open-connection ((var db) &body body)
  `(let ((,var (open-connection ,db)))
     (unwind-protect (progn ,@body)
       (close-connection ,var))))

(defun interrupt (conn)
  "Ask the query running on CONN to stop (from another thread)."
  (%interrupt (%live conn (%handle conn) "connection"))
  (values))

;;; Result

(defvar *result-size* nil)

(defun %result-size ()
  (or *result-size* (setf *result-size* (%shim-result-size))))

(defclass result ()
  ((pointer :initarg :pointer :accessor %pointer
            :documentation "Foreign duckdb_result (ours: freed by DESTROY-RESULT).")
   (names :initform nil :accessor %names)
   (types :initform nil :accessor %types)))

(defun %alloc-result ()
  (let ((p (cffi:foreign-alloc :uint8 :count (%result-size) :initial-element 0)))
    p))

(defun %result-or-error (state pointer sql)
  "Wrap POINTER in a RESULT, or signal DUCKDB-QUERY-ERROR (freeing it) when STATE failed."
  (if (= state +success+)
      (make-instance 'result :pointer pointer)
      (let ((message (%result-error pointer))
            (code (%result-error-type pointer)))
        (%destroy-result pointer)
        (cffi:foreign-free pointer)
        (error 'duckdb-query-error :message message :sql sql
                                   :error-type (error-type-keyword code)))))

(defun %result (result)
  (%live result (%pointer result) "result"))

(defun destroy-result (result)
  (let ((p (%pointer result)))
    (when p
      (setf (%pointer result) nil)
      (%destroy-result p)
      (cffi:foreign-free p)))
  (values))

(defmacro with-result ((var form) &body body)
  `(let ((,var ,form))
     (unwind-protect (progn ,@body)
       (destroy-result ,var))))

(defun result-column-count (result)
  (%column-count (%result result)))

(defun result-column-names (result)
  (or (%names result)
      (setf (%names result)
            (loop for i below (result-column-count result)
                  collect (cffi:foreign-string-to-lisp (%column-name (%result result) i)
                                                       :encoding :utf-8)))))

(defun result-column-types (result)
  "Column types as keywords (:integer, :varchar, :list, …)."
  (or (%types result)
      (setf (%types result)
            (loop for i below (result-column-count result)
                  collect (with-logical-type (type (%column-logical-type (%result result) i))
                            (type-keyword (%type-id type)))))))

(defun result-return-type (result)
  ":query-result, :changed-rows or :nothing."
  (case (%shim-result-return-type (%function-pointer "duckdb_result_return_type") (%result result))
    (1 :changed-rows) (2 :nothing) (3 :query-result) (t :invalid)))

(defun result-rows-changed (result)
  (%rows-changed (%result result)))

;;; Chunks

(defclass chunk ()
  ((handle :initarg :handle :accessor %handle)))

(defun fetch-chunk (result)
  "Next DATA CHUNK of RESULT (up to 2048 rows), or NIL when exhausted.
   The caller destroys it (DESTROY-CHUNK, or DO-CHUNKS)."
  (let ((h (%shim-fetch-chunk (%function-pointer "duckdb_fetch_chunk") (%result result))))
    (unless (cffi:null-pointer-p h)
      (make-instance 'chunk :handle h))))

(defun destroy-chunk (chunk)
  (let ((h (%handle chunk)))
    (when h
      (setf (%handle chunk) nil)
      (cffi:with-foreign-object (box :pointer)
        (setf (cffi:mem-ref box :pointer) h)
        (%destroy-chunk box))))
  (values))

(defun chunk-row-count (chunk)
  (%chunk-size (%live chunk (%handle chunk) "chunk")))

(defun chunk-column-count (chunk)
  (%chunk-column-count (%live chunk (%handle chunk) "chunk")))

(defun chunk-column-values (chunk column)
  "Simple-vector of COLUMN's values in CHUNK (:NULL for NULL)."
  (let ((vec (%chunk-vector (%live chunk (%handle chunk) "chunk") column)))
    (with-logical-type (type (%vector-type vec))
      (decode-vector vec type 0 (chunk-row-count chunk)))))

(defmacro do-chunks ((var result) &body body)
  "Run BODY for each chunk of RESULT, destroying each one after."
  (let ((r (gensym "RESULT")))
    `(loop with ,r = ,result
           for ,var = (fetch-chunk ,r)
           while ,var
           do (unwind-protect (progn ,@body)
                (destroy-chunk ,var)))))

(defun map-result-rows (function result)
  "Call FUNCTION with a simple-vector per row of RESULT, chunk by chunk.
   The vector is fresh for each row."
  (let ((ncols (result-column-count result)))
    (do-chunks (chunk result)
      (let ((columns (loop for c below ncols collect (chunk-column-values chunk c))))
        (dotimes (row (chunk-row-count chunk))
          (let ((values (make-array ncols)))
            (loop for c from 0 for column in columns
                  do (setf (svref values c) (svref column row)))
            (funcall function values))))))
  (values))

;;; Queries / prepared statements

(defun query (conn sql)
  "Run SQL (one or more statements) on CONN; RESULT of the last one."
  (check-type sql string)
  (let ((pointer (%alloc-result)))
    (%with-utf8 (s len sql)
      (%result-or-error (%query (%live conn (%handle conn) "connection") s pointer) pointer sql))))

(defclass prepared-statement ()
  ((handle :initarg :handle :accessor %handle)
   (sql :initarg :sql :reader statement-sql)))

(defun close-statement (statement)
  (let ((h (%handle statement)))
    (when h
      (setf (%handle statement) nil)
      (cffi:with-foreign-object (box :pointer)
        (setf (cffi:mem-ref box :pointer) h)
        (%destroy-prepare box))))
  (values))

(defun prepare (conn sql)
  "Prepare one SQL statement with ? or $n parameters."
  (check-type sql string)
  (cffi:with-foreign-object (out :pointer)
    (%with-utf8 (s len sql)
      (let* ((state (%prepare (%live conn (%handle conn) "connection") s out))
             (statement (make-instance 'prepared-statement :handle (cffi:mem-ref out :pointer)
                                                           :sql sql)))
        (unless (= state +success+)
          (let ((message (%prepare-error (%handle statement))))
            (close-statement statement)
            (error 'duckdb-query-error :message message :sql sql
                                       :error-type (message-error-type message))))
        statement))))

(defun %terminating-decimal-string (ratio)
  "Exact decimal text of RATIO when its expansion terminates, else NIL."
  (let ((d (denominator ratio)) (twos 0) (fives 0))
    (loop while (evenp d) do (setf d (/ d 2)) (incf twos))
    (loop while (zerop (mod d 5)) do (setf d (/ d 5)) (incf fives))
    (when (= d 1)
      (let* ((digits (max twos fives))
             (scaled (* (abs ratio) (expt 10 digits))))
        (multiple-value-bind (int frac) (floor scaled (expt 10 digits))
          (format nil "~:[~;-~]~d.~v,'0d" (minusp ratio) int digits frac))))))

(defun %bind-1 (h i value sql)
  (flet ((check (state)
           (unless (= state +success+)
             (error 'duckdb-query-error :sql sql
                                        :message (format nil "cannot bind parameter ~d to ~s"
                                                         i value)))))
    (etypecase value
      ((or null (eql :null)) (check (%bind-null h i)))
      ((eql t) (check (%bind-boolean h i t)))
      ((eql :false) (check (%bind-boolean h i nil)))
      ((signed-byte 64) (check (%bind-int64 h i value)))
      ;; Beyond int64 (HUGEINT / UBIGINT): bind the text; DuckDB casts.
      (integer (%with-utf8 (s len (princ-to-string value)) (check (%bind-varchar-length h i s len))))
      (ratio (let ((text (%terminating-decimal-string value)))
               (if text
                   (%with-utf8 (s len text) (check (%bind-varchar-length h i s len)))
                   (check (%bind-double h i (coerce value 'double-float))))))
      (float (check (%bind-double h i (coerce value 'double-float))))
      (string (%with-utf8 (s len value) (check (%bind-varchar-length h i s len))))
      ((vector (unsigned-byte 8))
       (cffi:with-pointer-to-vector-data (p (coerce value '(simple-array (unsigned-byte 8) (*))))
         (check (%bind-blob h i p (length value))))))))

(defun bind-parameters (statement params)
  "Bind PARAMS (a list, in parameter order). NIL and :NULL bind NULL, T and
   :FALSE bind booleans, integers, reals, strings and octet vectors bind
   their DuckDB types."
  (let ((h (%live statement (%handle statement) "statement"))
        (n (length params)))
    (unless (= n (%nparams h))
      (error 'duckdb-query-error :sql (statement-sql statement) :error-type :invalid-input
                                 :message (format nil "statement takes ~d parameters, got ~d"
                                                  (%nparams h) n)))
    (%clear-bindings h)
    (loop for value in params
          for i from 1
          do (%bind-1 h i value (statement-sql statement)))
    statement))

(defun execute-prepared (statement)
  (let ((pointer (%alloc-result)))
    (%result-or-error (%execute-prepared (%live statement (%handle statement) "statement") pointer)
                      pointer (statement-sql statement))))

(defun execute (conn sql &optional params)
  "Run SQL on CONN and return its RESULT. Without PARAMS SQL may hold several
   statements (DUCKDB_QUERY); with PARAMS it is prepared, bound and run."
  (if (null params)
      (query conn sql)
      (let ((statement (prepare conn sql)))
        (unwind-protect
             (progn (bind-parameters statement params)
                    (execute-prepared statement))
          (close-statement statement)))))
