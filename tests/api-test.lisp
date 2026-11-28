(in-package #:cl-stack-duckdb/tests)

(deftest library-version
  (ok (search "2.0" (ddb:library-version))))

(deftest query-columns-and-rows
  (with-conn (c)
    (ddb:with-result (r (ddb:query c "SELECT 42 AS answer, 'hi' AS greeting"))
      (ok (= 2 (ddb:result-column-count r)))
      (ok (equal '("answer" "greeting") (ddb:result-column-names r)))
      (ok (equal '(:integer :varchar) (ddb:result-column-types r)))
      (ok (eq :query-result (ddb:result-return-type r))))
    (ok (equal '((42 "hi")) (rows c "SELECT 42, 'hi'")))))

(deftest multiple-chunks
  (with-conn (c)
    (let ((n 0) (sum 0) (chunks 0))
      (ddb:with-result (r (ddb:query c "SELECT i FROM range(10000) t(i)"))
        (ddb:do-chunks (ch r)
          (incf chunks)
          (let ((col (ddb:chunk-column-values ch 0)))
            (incf n (length col))
            (incf sum (reduce #'+ col)))))
      (ok (= 10000 n))
      (ok (= (/ (* 9999 10000) 2) sum))
      (ok (> chunks 1) "more than one data chunk"))))

(deftest dml-rows-changed
  (with-conn (c)
    (ddb:destroy-result (ddb:query c "CREATE TABLE t (id INTEGER, name VARCHAR)"))
    (ddb:with-result (r (ddb:execute c "INSERT INTO t VALUES (?, ?), (?, ?)" '(1 "a" 2 "b")))
      (ok (= 2 (ddb:result-rows-changed r)))
      (ok (eq :changed-rows (ddb:result-return-type r))))
    (ok (equal '((1 "a") (2 "b")) (rows c "SELECT * FROM t ORDER BY id")))))

(deftest parameters
  (with-conn (c)
    (ok (equal '((1 "x" 2.5d0 :null t nil))
               (rows c "SELECT ?::INTEGER, ?, ?::DOUBLE, ?::INTEGER, ?::BOOLEAN, ?::BOOLEAN"
                     '(1 "x" 2.5d0 :null t :false))))
    (ok (= (expt 2 100) (one c "SELECT ?::HUGEINT" (list (expt 2 100)))) "bignum binds as text")
    (ok (= 1/4 (one c "SELECT ?::DECIMAL(10,2)" '(1/4))) "exact decimal round trip")
    (ok (equalp #(1 2 255) (one c "SELECT ?::BLOB" (list (coerce #(1 2 255) '(vector (unsigned-byte 8)))))))
    (ok (equal "ü→✓" (one c "SELECT ?" '("ü→✓"))) "UTF-8")
    (ok (signals (ddb:execute c "SELECT ?, ?" '(1)) 'ddb:duckdb-query-error)
        "parameter count mismatch")))

(deftest errors-carry-type-and-sql
  (with-conn (c)
    (let ((e (handler-case (ddb:query c "SELECT * FROM no_such_table")
               (ddb:duckdb-query-error (e) e))))
      (ok (typep e 'ddb:duckdb-query-error))
      (ok (eq :catalog (ddb:duckdb-error-type e)))
      (ok (equal "SELECT * FROM no_such_table" (ddb:duckdb-query-error-sql e))))
    (let ((e (handler-case (ddb:prepare c "SELEC 1")
               (ddb:duckdb-query-error (e) e))))
      (ok (eq :parser (ddb:duckdb-error-type e)) "prepare error type from the message"))
    (ddb:destroy-result (ddb:query c "CREATE TABLE u (id INTEGER PRIMARY KEY)"))
    (ddb:destroy-result (ddb:query c "INSERT INTO u VALUES (1)"))
    (let ((e (handler-case (ddb:execute c "INSERT INTO u VALUES (?)" '(1))
               (ddb:duckdb-query-error (e) e))))
      (ok (eq :constraint (ddb:duckdb-error-type e))))
    (ok (equal '((1)) (rows c "SELECT count(*) FROM u")) "connection still usable")))

(deftest close-is-idempotent
  (let* ((db (ddb:open-database))
         (c (ddb:open-connection db))
         (r (ddb:query c "SELECT 1")))
    (ddb:destroy-result r)
    (ddb:destroy-result r)
    (ok (signals (ddb:fetch-chunk r) 'ddb:duckdb-error) "a destroyed result is refused")
    (ddb:close-connection c)
    (ddb:close-connection c)
    (ok (signals (ddb:query c "SELECT 1") 'ddb:duckdb-error))
    (ddb:close-database db)
    (ddb:close-database db)
    (pass "double close is a no-op")))

(deftest file-database-persists
  (let ((path (merge-pathnames (format nil "cl-stack-duckdb-~36r.duckdb" (random (expt 36 6) (make-random-state t)))
                               (uiop:temporary-directory))))
    (unwind-protect
         (progn
           (ddb:with-database (db :path path)
             (ddb:with-open-connection (c db)
               (ddb:destroy-result (ddb:query c "CREATE TABLE p AS SELECT 7 AS x"))))
           (ddb:with-database (db :path path :config '(:access_mode "READ_ONLY"))
             (ddb:with-open-connection (c db)
               (ok (equal '((7)) (rows c "SELECT x FROM p"))))))
      (uiop:delete-file-if-exists path)
      (uiop:delete-file-if-exists (make-pathname :type "duckdb.wal" :defaults path)))))

(deftest bad-config-is-an-open-error
  (ok (signals (ddb:open-database :config '(:no_such_option "1")) 'ddb:duckdb-open-error)))
