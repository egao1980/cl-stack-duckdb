(in-package #:cl-stack-duckdb/tests)

(deftest appender-bulk-load
  (with-conn (c)
    (ddb:destroy-result (ddb:query c "CREATE TABLE m (id BIGINT, name VARCHAR, score DOUBLE, ok BOOLEAN, d DATE)"))
    (ddb:with-appender (a c "m")
      (dotimes (i 5000)
        (ddb:append-row a (list i (format nil "n~d" i) (/ i 2.0d0) (if (evenp i) t :false) "2024-01-01"))))
    (ok (equal '((5000 12497500 "n999" 2500)) 
               (rows c "SELECT count(*), sum(id), max(name), count(*) FILTER (WHERE ok) FROM m")))
    (ok (equal '((7 "n7" 3.5d0 nil "2024-01-01")) (rows c "SELECT * FROM m WHERE id = 7")))))

(deftest appender-nulls-and-schema
  (with-conn (c)
    (ddb:destroy-result (ddb:query c "CREATE SCHEMA s; CREATE TABLE s.t (a INTEGER, b VARCHAR)"))
    (ddb:with-appender (a c "t" :schema "s")
      (ddb:append-row a '(1 :null))
      (ddb:append-row a #(nil "x")))
    (ok (equal '((1 :null) (:null "x")) (rows c "SELECT * FROM s.t ORDER BY a NULLS LAST")))))

(deftest appender-errors
  (with-conn (c)
    (ok (signals (ddb:open-appender c "missing") 'ddb:duckdb-appender-error))
    (ddb:destroy-result (ddb:query c "CREATE TABLE e (a INTEGER)"))
    (ok (signals (ddb:with-appender (a c "e") (ddb:append-row a '(1 2)))
                 'ddb:duckdb-appender-error)
        "too many values for the row")
    (ok (signals (ddb:with-appender (a c "e") (ddb:append-row a '("not a number")))
                 'ddb:duckdb-appender-error)
        "a value DuckDB cannot cast")))
