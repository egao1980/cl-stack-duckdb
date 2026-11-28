(defpackage #:cl-stack-duckdb/tests
  (:use #:cl #:rove)
  (:local-nicknames (#:ddb #:cl-stack-duckdb)))
(in-package #:cl-stack-duckdb/tests)

(defmacro with-conn ((var) &body body)
  (let ((db (gensym "DB")))
    `(ddb:with-database (,db)
       (ddb:with-open-connection (,var ,db)
         ,@body))))

(defun rows (conn sql &optional params)
  "All rows of SQL as lists."
  (let ((out '()))
    (ddb:with-result (r (ddb:execute conn sql params))
      (ddb:map-result-rows (lambda (row) (push (coerce row 'list) out)) r))
    (nreverse out)))

(defun one (conn sql &optional params)
  (first (first (rows conn sql params))))
