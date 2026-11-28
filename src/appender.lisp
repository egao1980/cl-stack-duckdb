(in-package #:cl-stack-duckdb)

;;; Bulk load: the appender writes rows straight into a table, bypassing SQL
;;; parsing. Values convert like BIND-PARAMETERS; DuckDB casts each to the
;;; column type.

(defclass appender ()
  ((handle :initarg :handle :accessor %handle)
   (table :initarg :table :reader appender-table)))

(defun %appender-check (appender state what)
  (unless (= state +success+)
    (error 'duckdb-appender-error
           :message (format nil "~a on ~a: ~a" what (appender-table appender)
                            (or (%appender-error (%handle appender)) "failed")))))

(defun open-appender (conn table &key schema)
  (cffi:with-foreign-object (out :pointer)
    (let ((state (if schema
                     (cffi:with-foreign-string (s schema :encoding :utf-8)
                       (%appender-create (%live conn (%handle conn) "connection") s table out))
                     (%appender-create (%live conn (%handle conn) "connection")
                                       (cffi:null-pointer) table out)))
          (appender (make-instance 'appender :handle (cffi:mem-ref out :pointer) :table table)))
      (unless (= state +success+)
        (let ((message (%appender-error (%handle appender))))
          (%destroy-appender-handle appender)
          (error 'duckdb-appender-error :message message)))
      appender)))

(defun %append-1 (appender value)
  (let ((h (%live appender (%handle appender) "appender")))
    (%appender-check
     appender
     (etypecase value
       ((or null (eql :null)) (%append-null h))
       ((eql t) (%append-bool h t))
       ((eql :false) (%append-bool h nil))
       ((signed-byte 64) (%append-int64 h value))
       (integer (%with-utf8 (s len (princ-to-string value)) (%append-varchar-length h s len)))
       (ratio (let ((text (%terminating-decimal-string value)))
                (if text
                    (%with-utf8 (s len text) (%append-varchar-length h s len))
                    (%append-double h (coerce value 'double-float)))))
       (float (%append-double h (coerce value 'double-float)))
       (string (%with-utf8 (s len value) (%append-varchar-length h s len)))
       ((vector (unsigned-byte 8))
        (cffi:with-pointer-to-vector-data (p (coerce value '(simple-array (unsigned-byte 8) (*))))
          (%append-blob h p (length value)))))
     "append")))

(defun append-row (appender values)
  "Append one row: VALUES is a sequence in column order."
  (map nil (lambda (v) (%append-1 appender v)) values)
  (%appender-check appender (%appender-end-row (%handle appender)) "end row")
  appender)

(defun flush-appender (appender)
  (%appender-check appender (%appender-flush (%live appender (%handle appender) "appender"))
                   "flush")
  (values))

(defun %destroy-appender-handle (appender)
  (let ((h (%handle appender)))
    (when h
      (setf (%handle appender) nil)
      (cffi:with-foreign-object (box :pointer)
        (setf (cffi:mem-ref box :pointer) h)
        (%appender-destroy box)))))

(defun close-appender (appender)
  "Flush and close APPENDER, then free it. Idempotent."
  (when (%handle appender)
    (unwind-protect
         (%appender-check appender (%appender-close (%handle appender)) "close")
      (%destroy-appender-handle appender)))
  (values))

(defmacro with-appender ((var conn table &rest keys) &body body)
  "Open an appender, run BODY, close (flush) it on normal exit; on a
   non-local exit free it without flushing the rows still buffered."
  (let ((ok (gensym "OK")))
    `(let ((,var (open-appender ,conn ,table ,@keys))
           (,ok nil))
       (unwind-protect
            (multiple-value-prog1 (progn ,@body) (setf ,ok t))
         (if ,ok
             (close-appender ,var)
             (%destroy-appender-handle ,var))))))
