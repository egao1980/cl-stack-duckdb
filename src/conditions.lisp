(in-package #:cl-stack-duckdb)

(define-condition duckdb-error (error)
  ((message :initarg :message :initform nil :reader duckdb-error-message)
   (error-type :initarg :error-type :initform nil :reader duckdb-error-type
               :documentation "Keyword from duckdb_error_type (:constraint, :catalog, …) or NIL."))
  (:report (lambda (c s)
             (format s "DuckDB error~@[ (~(~a~))~]~@[: ~a~]"
                     (duckdb-error-type c) (duckdb-error-message c)))))

(define-condition duckdb-open-error (duckdb-error) ()
  (:documentation "Opening a database or a connection failed."))

(define-condition duckdb-query-error (duckdb-error)
  ((sql :initarg :sql :initform nil :reader duckdb-query-error-sql))
  (:documentation "Preparing, binding or running a statement failed."))

(define-condition duckdb-appender-error (duckdb-error) ()
  (:documentation "An appender call failed."))

(define-condition duckdb-precision-loss (duckdb-error)
  ((column :initarg :column :reader duckdb-precision-loss-column)
   (value :initarg :value :reader duckdb-precision-loss-value))
  (:report (lambda (c s)
             (format s "Column ~a: ~a ns does not fit DuckDB's INTERVAL, which counts ~
                        microseconds (restarts: CONTINUE cuts to microseconds, SPLIT-NANOS adds a ~
                        <name>_nanos column, USE-BIGINT stores BIGINT nanoseconds)"
                     (duckdb-precision-loss-column c) (duckdb-precision-loss-value c))))
  (:documentation "Appending would drop part of a value: a (:duration :ns) value that is
   not a whole number of microseconds. Restarts (stack-duckdb-arrow): CONTINUE stores
   INTERVAL cut to microseconds, SPLIT-NANOS stores INTERVAL plus <name>_nanos (SMALLINT,
   0-999), USE-BIGINT stores BIGINT nanoseconds."))

(define-condition duckdb-unsupported-type (duckdb-error)
  ((type-name :initarg :type-name :reader duckdb-unsupported-type-name))
  (:report (lambda (c s)
             (format s "DuckDB column type ~(~a~) is not decoded by cl-stack-duckdb ~
                        (USE-VALUE supplies a value for every row)"
                     (duckdb-unsupported-type-name c)))))

(defparameter *error-types*
  #(:invalid :out-of-range :conversion :unknown-type :decimal :mismatch-type
    :divide-by-zero :object-size :invalid-type :serialization :transaction
    :not-implemented :expression :catalog :parser :planner :scheduler :executor
    :constraint :index :stat :connection :syntax :settings :binder :network
    :optimizer :null-pointer :io :interrupt :fatal :internal :invalid-input
    :out-of-memory :permission :parameter-not-resolved :parameter-not-allowed
    :dependency :http :missing-extension :autoload :sequence nil
    :data-corruption :resource-in-use)
  "duckdb_error_type values by index (42 is unassigned).")

(defun error-type-keyword (code)
  (and (< -1 code (length *error-types*)) (aref *error-types* code)))

(defun message-error-type (message)
  "Error type from a message's \"Catalog Error: …\" prefix (prepare errors carry no code)."
  (let ((colon (and message (search " Error:" message))))
    (when colon
      (let ((name (substitute #\- #\Space (string-upcase (subseq message 0 colon)))))
        (find name *error-types* :key (lambda (k) (and k (symbol-name k))) :test #'equal)))))
