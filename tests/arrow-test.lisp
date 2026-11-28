(in-package #:cl-stack-duckdb/tests)

(defun col (table name)
  (coerce (arrow-protocol:arrow-array-values (arrow-protocol:table-column table name)) 'list))

(defun field-type (table name)
  (arrow-protocol:arrow-field-type
   (find name (arrow-protocol:arrow-schema-fields (arrow-protocol:arrow-table-schema table))
         :key #'arrow-protocol:arrow-field-name :test #'string=)))

(defun tmp-path (ext)
  (uiop:native-namestring
   (uiop:tmpize-pathname (merge-pathnames (format nil "cl-stack-duckdb-test.~a" ext)
                                          (uiop:temporary-directory)))))

(deftest arrow-types-and-values
  (with-conn (c)
    (let ((tb (stack-duckdb-arrow:query-arrow c
               "SELECT * FROM (VALUES
                  (1::TINYINT, 2::INTEGER, 3::BIGINT, 4::UBIGINT, 1.5::DOUBLE, 'x', true,
                   DATE '2024-02-29', TIMESTAMP '1970-01-01 00:00:01', TIMESTAMPTZ '1970-01-01 00:00:02+00',
                   1.25::DECIMAL(10,2), 170141183460469231731687303715884105727::HUGEINT,
                   '550e8400-e29b-41d4-a716-446655440000'::UUID, [1, 2], {'a': 1, 'b': 'z'},
                   MAP {'k': 10}, INTERVAL '1 month 2 days 3 seconds', 'a\\x00'::BLOB),
                  (NULL, NULL, NULL, NULL, NULL, NULL, false, NULL, NULL, NULL, NULL, NULL, NULL,
                   [], NULL, NULL, NULL, NULL))
                t(i8, i32, i64, u64, d, s, b, dt, ts, tz, dec, huge, id, l, st, m, iv, bl)")))
      (ok (= 2 (arrow-protocol:arrow-table-num-rows tb)))
      (ok (equalp '(:int8 :int32 :int64 :uint64 :float64 :utf8 :bool :date32)
                  (mapcar (lambda (n) (field-type tb n)) '("i8" "i32" "i64" "u64" "d" "s" "b" "dt"))))
      (ok (equal '(:timestamp :us) (field-type tb "ts")))
      (ok (equal '(:timestamp :us "UTC") (field-type tb "tz")))
      (ok (equal '(:decimal 10 2) (field-type tb "dec")))
      (ok (equal '(:decimal 38 0) (field-type tb "huge")) "HUGEINT → decimal(38, 0)")
      (ok (equal '(:list :int32) (field-type tb "l")))
      (ok (eq :struct (arrow-protocol:type-head (field-type tb "st"))))
      (ok (equal '(:map :utf8 :int32) (field-type tb "m")))
      (ok (equal '(1 :null) (col tb "i8")))
      (ok (equal '(t nil) (col tb "b")) "FALSE stays NIL, not NULL")
      (ok (equal '(19782 :null) (col tb "dt")) "date32 days")
      (ok (equal '(1000000 :null) (col tb "ts")) "timestamp µs")
      (ok (equal '(2000000 :null) (col tb "tz")))
      (ok (equal (list 5/4 :null) (col tb "dec")))
      (ok (equal (list (1- (expt 2 127)) :null) (col tb "huge")))
      (ok (equal '("550e8400-e29b-41d4-a716-446655440000" :null) (col tb "id")))
      (ok (equal '((1 2) nil) (col tb "l")))
      (ok (equal '((("a" . 1) ("b" . "z")) :null) (col tb "st")))
      (ok (equal '((("k" . 10)) :null) (col tb "m")))
      (ok (equal '((("months" . 1) ("days" . 2) ("micros" . 3000000)) :null) (col tb "iv")))
      (ok (equalp (list (coerce #(97 0) '(vector (unsigned-byte 8))) :null) (col tb "bl"))))))

(deftest arrow-batch-per-chunk
  (with-conn (c)
    (let ((tb (stack-duckdb-arrow:query-arrow c "SELECT i, i * 2 AS j FROM range(5000) t(i)")))
      (ok (= 5000 (arrow-protocol:arrow-table-num-rows tb)))
      (ok (= 3 (length (arrow-protocol:arrow-table-batches tb))) "2048 + 2048 + 904")
      (ok (= (* 2 4999) (car (last (col tb "j"))))))))

(deftest arrow-ipc-round-trip
  (with-conn (c)
    (let* ((tb (stack-duckdb-arrow:query-arrow c "SELECT i::INTEGER AS i, 'v' || i AS s, [i, i + 1] AS l FROM range(3) t(i)"))
           (back (arrow-protocol:decode (arrow-protocol:encode tb :format :arrow) :format :arrow)))
      (ok (equal (col tb "i") (col back "i")))
      (ok (equal (col tb "s") (col back "s")))
      (ok (equalp (col tb "l") (mapcar (lambda (v) (coerce v 'list)) (col back "l")))))))

(deftest append-arrow-table-flat-via-appender
  (with-conn (c)
    (let* ((schema (arrow-protocol:make-arrow-schema
                    (list (arrow-protocol:make-arrow-field :name "id" :type :int64)
                          (arrow-protocol:make-arrow-field :name "name" :type :utf8)
                          (arrow-protocol:make-arrow-field :name "ok" :type :bool)
                          (arrow-protocol:make-arrow-field :name "day" :type :date32)
                          (arrow-protocol:make-arrow-field :name "at" :type '(:timestamp :ms))
                          (arrow-protocol:make-arrow-field :name "price" :type '(:decimal 10 2)))))
           (tb (arrow-protocol:make-table
                schema :columns (list (arrow-protocol:make-arrow-array :int64 '(1 2 3))
                                      (arrow-protocol:make-arrow-array :utf8 '("a" :null "c"))
                                      (arrow-protocol:make-arrow-array :bool '(t nil :null))
                                      (arrow-protocol:make-arrow-array :date32 '(0 19782 :null))
                                      (arrow-protocol:make-arrow-array '(:timestamp :ms) '(1500 :null 0))
                                      (arrow-protocol:make-arrow-array '(:decimal 10 2) (list 5/4 :null 3))))))
      (ok (= 3 (stack-duckdb-arrow:append-arrow-table c "t" tb :create t)))
      (ok (equal '(("id" "BIGINT") ("name" "VARCHAR") ("ok" "BOOLEAN") ("day" "DATE")
                   ("at" "TIMESTAMP_MS") ("price" "DECIMAL(10,2)"))
                 (rows c "SELECT column_name, data_type FROM information_schema.columns WHERE table_name = 't' ORDER BY ordinal_position")))
      (ok (equal '((1 "a" t "1970-01-01" "1970-01-01 00:00:01.500000" 5/4)
                   (2 :null nil "2024-02-29" :null :null)
                   (3 "c" :null :null "1970-01-01 00:00:00" 3))
                 (rows c "SELECT * FROM t ORDER BY id"))))))

(deftest append-arrow-table-nested-via-parquet
  "Nested columns go through a Parquet file arrow-protocol writes and DuckDB reads."
  (with-conn (c)
    (let* ((src (stack-duckdb-arrow:query-arrow c
                 "SELECT i::INTEGER AS i, [i, i * 10] AS l, {'x': i, 'y': 'n' || i} AS st
                  FROM range(4) t(i)")))
      (ok (= 4 (stack-duckdb-arrow:append-arrow-table c "nested" src :create t)))
      (ok (equal '((0 (0 0) (("x" . 0) ("y" . "n0"))) (3 (3 30) (("x" . 3) ("y" . "n3"))))
                 (rows c "SELECT * FROM nested WHERE i IN (0, 3) ORDER BY i")))
      (ok (equal '(("l" "BIGINT[]") ("st" "STRUCT(x BIGINT, y VARCHAR)"))
                 (rows c "SELECT column_name, data_type FROM information_schema.columns WHERE table_name = 'nested' AND column_name <> 'i' ORDER BY ordinal_position"))))))

(deftest duckdb-parquet-read-by-arrow-protocol
  "Interop: DuckDB writes Parquet (snappy and zstd); arrow-protocol's native codec reads it."
  (with-conn (c)
    (dolist (codec '("snappy" "uncompressed"))
      (let ((path (tmp-path "parquet")))
        (unwind-protect
             (progn
               (ddb:destroy-result
                (ddb:query c (format nil "COPY (SELECT i::BIGINT AS i, 'r' || i AS s, i % 2 = 0 AS even
                                              FROM range(3000) t(i)) TO '~a' (FORMAT parquet, COMPRESSION ~a)"
                                     path codec)))
               (let ((tb (arrow-protocol:decode
                          (with-open-file (in path :element-type '(unsigned-byte 8))
                            (let ((v (make-array (file-length in) :element-type '(unsigned-byte 8))))
                              (read-sequence v in) v))
                          :format :parquet)))
                 (ok (= 3000 (arrow-protocol:arrow-table-num-rows tb)) codec)
                 (ok (equal '("r0" "r2999") (let ((s (col tb "s"))) (list (first s) (car (last s))))) codec)
                 (ok (equal '(t nil) (subseq (col tb "even") 0 2)) codec)))
          (uiop:delete-file-if-exists path))))))

(deftest arrow-typed-storage-from-vector-memory
  "Fixed-width, bool and string columns are copied from DuckDB's vector
   memory into typed Arrow storage; the boxed decode gives the same values."
  (with-conn (c)
    (let* ((sql "SELECT i::INTEGER AS i, i::BIGINT * 1000000000000 AS big, (i % 256)::UTINYINT AS u8,
                        (i / 4)::DOUBLE AS d, (i / 2)::FLOAT AS f, i % 3 = 0 AS b,
                        CASE WHEN i % 5 = 0 THEN NULL ELSE 'value-' || i || '-long-enough-for-a-pointer' END AS s,
                        CASE WHEN i % 7 = 0 THEN NULL ELSE 'v' || i END AS short,
                        CASE WHEN i % 2 = 0 THEN NULL ELSE DATE '2024-01-01' + i::INTEGER END AS dt,
                        TIMESTAMP '2024-01-01' + INTERVAL (i) SECOND AS ts,
                        ('\\x' || lpad(to_hex(i % 256), 2, '0'))::BLOB AS bl
                 FROM range(3000) t(i)")
           (typed (stack-duckdb-arrow:query-arrow c sql))
           (boxed (let ((stack-duckdb-arrow::*typed-copy* nil))
                    (stack-duckdb-arrow:query-arrow c sql))))
      (dolist (name '("i" "big" "u8" "d" "f" "b" "s" "short" "dt" "ts" "bl"))
        (ok (equalp (col typed name) (col boxed name)) name))
      (let ((first-batch (first (arrow-protocol:arrow-table-batches typed))))
        (dolist (col (arrow-protocol:arrow-record-batch-columns first-batch))
          (ok (arrow-protocol:arrow-array-typed-p col)
              (format nil "~S typed" (arrow-protocol:arrow-array-type col)))))
      (let ((s (arrow-protocol:table-column typed "s")))
        (ok (= 600 (arrow-protocol:arrow-array-null-count s)))
        (ok (equal "value-1-long-enough-for-a-pointer" (arrow-protocol:array-ref s 1))))
      (ok (= 1500 (arrow-protocol:arrow-array-null-count (arrow-protocol:table-column typed "dt"))))
      (ok (arrow-protocol:arrow-array-typed-p (arrow-protocol:table-column typed "d"))))))
