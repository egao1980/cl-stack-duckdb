(in-package #:cl-stack-duckdb/tests)

(deftest integer-and-float-types
  (with-conn (c)
    (ok (equal '((-1 -2 -3 -4 1 2 3 4))
               (rows c "SELECT -1::TINYINT, -2::SMALLINT, -3::INTEGER, -4::BIGINT,
                               1::UTINYINT, 2::USMALLINT, 3::UINTEGER, 4::UBIGINT")))
    (ok (= (1- (expt 2 64)) (one c "SELECT 18446744073709551615::UBIGINT")))
    (ok (= (- (expt 2 127)) (one c "SELECT (-170141183460469231731687303715884105728)::HUGEINT")))
    (ok (= (1- (expt 2 128)) (one c "SELECT 340282366920938463463374607431768211455::UHUGEINT")))
    (ok (= 1.5 (one c "SELECT 1.5::FLOAT")))
    (ok (= 0.25d0 (one c "SELECT 0.25::DOUBLE")))))

(deftest decimal-is-exact
  (with-conn (c)
    (ok (= 123/100 (one c "SELECT 1.23::DECIMAL(4,2)")))
    (ok (= -1/1000 (one c "SELECT (-0.001)::DECIMAL(18,3)")))
    (ok (= 12345678901234567890123/1000 (one c "SELECT 12345678901234567890.123::DECIMAL(38,3)"))
        "hugeint-backed decimal")))

(deftest strings-blobs-uuid
  (with-conn (c)
    (ok (equal "short" (one c "SELECT 'short'")) "inlined (<= 12 bytes)")
    (ok (equal "a string longer than twelve bytes" (one c "SELECT 'a string longer than twelve bytes'")))
    (ok (equal "" (one c "SELECT ''")))
    (ok (equalp #(97 0 98) (one c "SELECT 'a\\x00b'::BLOB")))
    (ok (equal "550e8400-e29b-41d4-a716-446655440000"
               (one c "SELECT '550e8400-e29b-41d4-a716-446655440000'::UUID")))
    (ok (equal "00000000-0000-0000-0000-000000000000"
               (one c "SELECT '00000000-0000-0000-0000-000000000000'::UUID")))))

(deftest nulls-and-booleans
  (with-conn (c)
    (ok (equal '((:null :null t nil)) (rows c "SELECT NULL, NULL::INTEGER, true, false")))
    (ok (equal '((1) (:null) (3)) (rows c "SELECT * FROM (VALUES (1), (NULL), (3)) t(x)")))))

(deftest temporal-types
  (with-conn (c)
    (ok (equal "2024-02-29" (one c "SELECT DATE '2024-02-29'")))
    (ok (equal "1969-12-31" (one c "SELECT DATE '1969-12-31'")))
    (ok (equal "12:34:56.000789" (one c "SELECT TIME '12:34:56.000789'")))
    (ok (equal "2024-01-31 12:34:56" (one c "SELECT TIMESTAMP '2024-01-31 12:34:56'")))
    (ok (equal "2024-01-31 12:34:56.500000" (one c "SELECT TIMESTAMP '2024-01-31 12:34:56.5'")))
    (ok (equal "2024-01-31 12:34:56" (one c "SELECT '2024-01-31 12:34:56'::TIMESTAMP_S")))
    (ok (equal "2024-01-31 12:34:56" (one c "SELECT '2024-01-31 12:34:56'::TIMESTAMP_NS")))
    (ok (equal "infinity" (one c "SELECT 'infinity'::DATE")))
    (ddb:destroy-result (ddb:query c "SET TimeZone = 'UTC'"))
    (ok (equal "2024-01-31 12:34:56+00" (one c "SELECT TIMESTAMPTZ '2024-01-31 12:34:56+00'")))
    (let ((ddb:*temporal-format* :raw))
      (ok (= 19782 (one c "SELECT DATE '2024-02-29'")) "raw days since epoch")
      (ok (= 1000000 (one c "SELECT TIMESTAMP '1970-01-01 00:00:01'")) "raw micros"))
    (ok (equal '(:months 14 :days 3 :micros 4000000)
               (one c "SELECT INTERVAL '1 year 2 months 3 days 4 seconds'")))))

(deftest nested-types
  (with-conn (c)
    (ok (equal '(1 2 3) (one c "SELECT [1, 2, 3]")))
    (ok (equal '(((1 2)) (nil) ((:null))) (rows c "SELECT * FROM (VALUES ([1, 2]), ([]), ([NULL])) t(l)"))
        "empty list is NIL; a NULL element is :NULL")
    (ok (equal '(("a" . 1) ("b" . "x")) (one c "SELECT {'a': 1, 'b': 'x'}")))
    (ok (equal '(("k1" . 10) ("k2" . 20)) (one c "SELECT MAP {'k1': 10, 'k2': 20}")))
    (ok (equal '((1 2) (3)) (one c "SELECT [[1, 2], [3]]")))
    (ok (equal '(1 2 3) (one c "SELECT [1, 2, 3]::INTEGER[3]")) "fixed-size ARRAY")
    (ok (equal '(("v" . (1 2))) (one c "SELECT {'v': [1, 2]}")))
    (ok (equal '(((1)) (:null) ((2 3))) (rows c "SELECT * FROM (VALUES ([1]), (NULL), ([2, 3])) t(l)"))
        "NULL list row")))

(deftest enum-type
  (with-conn (c)
    (ddb:destroy-result (ddb:query c "CREATE TYPE mood AS ENUM ('sad', 'ok', 'happy')"))
    (ok (equal '(("happy") ("sad") (:null))
               (rows c "SELECT * FROM (VALUES ('happy'::mood), ('sad'::mood), (NULL::mood)) t(m)")))))

(deftest unsupported-type-offers-use-value
  (with-conn (c)
    (ok (signals (one c "SELECT '101'::BIT") 'ddb:duckdb-unsupported-type))
    (ok (equal :skipped
               (handler-bind ((ddb:duckdb-unsupported-type
                                (lambda (e) (declare (ignore e)) (use-value :skipped))))
                 (one c "SELECT '101'::BIT"))))))

(deftest float-edge-values-under-lisp-fp-traps
  "SBCL on x86-64 and Windows runs with FP traps enabled; DuckDB's own float
   work (and its worker threads) must not trap. Inf / NaN come back as Lisp
   float infinities / NaNs."
  (with-conn (c)
    (ok (= 49999.5d0 (one c "SELECT avg(i::DOUBLE) FROM range(100000) t(i)"))
        "parallel aggregate")
    (ok (equal '((7 7)) (rows c "SELECT count(*), count(x) FROM (SELECT sqrt(i::DOUBLE) / 3 AS x FROM range(7) t(i))"))
        "inexact intermediates")
    (let ((row (first (rows c "SELECT 'inf'::DOUBLE, '-inf'::DOUBLE, 'nan'::DOUBLE, 1e308::DOUBLE * 10"))))
      (ok (float-features:float-infinity-p (first row)))
      (ok (float-features:float-infinity-p (second row)))
      (ok (float-features:float-nan-p (third row)))
      (ok (float-features:float-infinity-p (fourth row)) "overflow is +inf"))))
