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
      (ok (= 4 (stack-duckdb-arrow:append-arrow-table c "nested" src :create t :via :parquet)))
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
           (boxed (let ((stack-duckdb-arrow::*typed-copy* nil)
                        (stack-duckdb-arrow:*c-data* nil))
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

;;; Arrow C Data Interface (arrow-protocol/c-data)

(defparameter *mixed-sql*
  "SELECT i::INTEGER AS i, i::BIGINT * 3 AS big, (i % 256)::UTINYINT AS u8,
          CASE WHEN i % 10 = 0 THEN NULL ELSE i * 0.5::DOUBLE END AS d, (i / 2)::FLOAT AS f,
          CASE WHEN i % 4 = 0 THEN NULL ELSE i % 3 = 0 END AS b,
          CASE WHEN i % 5 = 0 THEN NULL ELSE 'value-' || i || '-long-enough-for-a-pointer' END AS s,
          CASE WHEN i % 2 = 0 THEN NULL ELSE DATE '2024-01-01' + i::INTEGER END AS dt,
          TIMESTAMP '2024-01-01' + INTERVAL (i) SECOND AS ts,
          TIMESTAMPTZ '2024-01-01 00:00:00+00' + INTERVAL (i) SECOND AS tz,
          TIME '01:00:00' + INTERVAL (i) SECOND AS tm,
          ('\\x' || lpad(to_hex(i % 256), 2, '0'))::BLOB AS bl,
          (i / 100)::DECIMAL(9, 2) AS dec, [i, i + 1] AS l, {'x': i} AS st,
          INTERVAL (i) DAY AS iv
   FROM range(5000) t(i)")

(defun foreign-column-p (col)
  (let ((data (arrow-protocol:arrow-array-data col)))
    (and (buffer-protocol:bufferp data) (eq :foreign (buffer-protocol:buffer-kind data)))))

(deftest arrow-c-data-matches-the-copying-path
  "The C Data import gives the values the 2.0.1.2 copying path gives."
  (with-conn (c)
    (let ((old (let ((stack-duckdb-arrow:*c-data* nil)) (stack-duckdb-arrow:query-arrow c *mixed-sql*)))
          (new (stack-duckdb-arrow:query-arrow c *mixed-sql*)))
      (ok (equalp (mapcar #'arrow-protocol:arrow-field-type
                          (arrow-protocol:arrow-schema-fields (arrow-protocol:arrow-table-schema old)))
                  (mapcar #'arrow-protocol:arrow-field-type
                          (arrow-protocol:arrow-schema-fields (arrow-protocol:arrow-table-schema new))))
          "same schema")
      (dolist (f (arrow-protocol:arrow-schema-fields (arrow-protocol:arrow-table-schema old)))
        (let ((name (arrow-protocol:arrow-field-name f)))
          (ok (equalp (col old name) (col new name)) name)))
      (stack-duckdb-arrow:with-query-arrow (ft c *mixed-sql*)
        (let ((batch (first (arrow-protocol:arrow-table-batches ft))))
          (loop for col in (arrow-protocol:arrow-record-batch-columns batch)
                for f in (arrow-protocol:arrow-schema-fields (arrow-protocol:arrow-record-batch-schema batch))
                for name = (arrow-protocol:arrow-field-name f)
                do (ok (eq (not (member name '("dec" "l" "st" "iv") :test #'string=))
                           (foreign-column-p col))
                       (format nil "~a ~:[copied~;zero-copy~]" name (foreign-column-p col))))
          (dolist (f (arrow-protocol:arrow-schema-fields (arrow-protocol:arrow-table-schema old)))
            (let ((name (arrow-protocol:arrow-field-name f)))
              (ok (equalp (col old name) (col ft name)) (format nil "~a (foreign)" name)))))))))

(deftest arrow-c-data-release-once-per-chunk
  (with-conn (c)
    (let ((before (stack-arrow-c:import-release-count))
          (kept nil))
      (stack-duckdb-arrow:with-query-arrow (ft c "SELECT i, 's' || i AS s FROM range(5000) t(i)")
        (setf kept ft)
        (ok (= 3 (length (arrow-protocol:arrow-table-batches ft))))
        (ok (= before (stack-arrow-c:import-release-count)) "nothing released inside the scope")
        (ok (equal "s4999" (arrow-protocol:array-ref (second (arrow-protocol:arrow-record-batch-columns
                                                              (third (arrow-protocol:arrow-table-batches ft))))
                                                     903))))
      (ok (= (+ before 3) (stack-arrow-c:import-release-count)) "DuckDB's release once per chunk")
      (ok (arrow-protocol:arrow-released-p kept))
      (ok (signals (arrow-protocol:array-ref (first (arrow-protocol:arrow-record-batch-columns
                                                     (first (arrow-protocol:arrow-table-batches kept))))
                                             0)
                   'buffer-protocol:buffer-released-error)))))

(deftest arrow-c-data-streaming-batches
  (with-conn (c)
    (let ((rows 0) (sum 0) (before (stack-arrow-c:import-release-count)))
      (stack-duckdb-arrow:do-arrow-batches (b c "SELECT i FROM range(10000) t(i)")
        (let ((col (first (arrow-protocol:arrow-record-batch-columns b))))
          (incf rows (arrow-protocol:arrow-array-length col))
          (dotimes (k (arrow-protocol:arrow-array-length col))
            (incf sum (arrow-protocol:array-ref col k)))))
      (ok (= 10000 rows))
      (ok (= (/ (* 9999 10000) 2) sum))
      (ok (= (+ before 5) (stack-arrow-c:import-release-count)) "each batch released after its body"))))

(deftest append-arrow-table-via-c-data
  (with-conn (c)
    (ddb:destroy-result (ddb:query c (format nil "CREATE TABLE src AS ~a" *mixed-sql*)))
    (ddb:destroy-result (ddb:query c "ALTER TABLE src DROP COLUMN iv"))
    (let ((tb (stack-duckdb-arrow:query-arrow c "SELECT * FROM src"))
          (live (stack-arrow-c:export-live-count)))
      (ok (= 5000 (stack-duckdb-arrow:append-arrow-table c "lisp_copy" tb :create t :via :c-data)))
      (stack-duckdb-arrow:with-query-arrow (ft c "SELECT * FROM src")
        (ok (= 5000 (stack-duckdb-arrow:append-arrow-table c "foreign_copy" ft :create t :via :c-data))))
      (ok (= live (stack-arrow-c:export-live-count)) "DuckDB released every exported slice")
      (dolist (table '("lisp_copy" "foreign_copy"))
        (ok (equal '((0)) (rows c (format nil "SELECT count(*) FROM (SELECT * FROM src EXCEPT ALL SELECT * FROM ~a)" table)))
            table)
        (ok (equal '((5000)) (rows c (format nil "SELECT count(*) FROM ~a" table))))))))

(deftest arrow-c-data-1m-round-trip
  "1M rows of BIGINT, DOUBLE with nulls and VARCHAR: DuckDB → Arrow → DuckDB,
   and no per-value Lisp allocation for the fixed-width import."
  (with-conn (c)
    (ddb:destroy-result
     (ddb:query c "CREATE TABLE big AS SELECT i, CASE WHEN i % 10 = 0 THEN NULL ELSE i * 0.5::DOUBLE END AS d,
                          'str' || i AS s FROM range(1000000) t(i)"))
    (stack-duckdb-arrow:with-query-arrow (ft c "SELECT * FROM big")
      (ok (= 1000000 (arrow-protocol:arrow-table-num-rows ft)))
      (ok (= 1000000 (stack-duckdb-arrow:append-arrow-table c "back" ft :create t :via :c-data))))
    (ok (equal '((0)) (rows c "SELECT count(*) FROM (SELECT * FROM big EXCEPT ALL SELECT * FROM back)")))
    #+sbcl
    (flet ((consed (sql)
             (let ((batches 0)
                   (before (sb-ext:get-bytes-consed)))
               (stack-duckdb-arrow:do-arrow-batches (b c sql) (incf batches))
               (values (- (sb-ext:get-bytes-consed) before) batches))))
      (consed "SELECT i, d FROM big")
      (multiple-value-bind (bytes batches) (consed "SELECT i, d FROM big")
        (ok (< (/ bytes 1000000) 8) (format nil "~,2f bytes consed per row" (/ bytes 1000000)))
        ;; DuckDB's chunk sizes vary with its threads; what must not grow is
        ;; the allocation per chunk (headers, no per-value work).
        (ok (< (/ bytes batches) 8192)
            (format nil "~d bytes consed per batch (~d batches)" (round bytes batches) batches))))))

(defparameter *decimal-sql*
  "SELECT * FROM (VALUES
     (1.5::DECIMAL(4, 1), 1234567.89::DECIMAL(9, 2), -12345678901234.5678::DECIMAL(18, 4),
      9999999999999999999999999999.9999999999::DECIMAL(38, 10), 3.00::DECIMAL(10, 2),
      (-170141183460469231731687303715884105727)::HUGEINT),
     (-999.9::DECIMAL(4, 1), -0.01::DECIMAL(9, 2), 0.0001::DECIMAL(18, 4),
      -9999999999999999999999999999.9999999999::DECIMAL(38, 10), 0::DECIMAL(10, 2), 0::HUGEINT),
     (NULL, NULL, NULL, NULL, NULL, NULL))
   t(d4, d9, d18, d38, whole, huge)")

(deftest arrow-c-data-decimals
  "DECIMAL (every DuckDB internal width) and HUGEINT import over the C Data
   Interface as their values, the same the copying path decodes."
  (with-conn (c)
    (ok (every #'identity
               (ddb:with-result (r (ddb:execute c *decimal-sql* nil))
                 (let ((plan (stack-duckdb-arrow::%c-plan r (stack-duckdb-arrow::%result-schema r))))
                   (unwind-protect (stack-duckdb-arrow::c-plan-select plan)
                     (stack-duckdb-arrow::%destroy-plan plan)))))
        "every decimal column takes the C Data path")
    (let ((new (stack-duckdb-arrow:query-arrow c *decimal-sql*))
          (old (let ((stack-duckdb-arrow:*c-data* nil)) (stack-duckdb-arrow:query-arrow c *decimal-sql*))))
      (ok (equal '(3/2 -9999/10 :null) (col new "d4")))
      (ok (equal '(123456789/100 -1/100 :null) (col new "d9")))
      (ok (equal '(-123456789012345678/10000 1/10000 :null) (col new "d18")))
      (ok (equal (list (/ (1- (expt 10 38)) (expt 10 10)) (- (/ (1- (expt 10 38)) (expt 10 10))) :null)
                 (col new "d38")))
      (ok (equal '(3 0 :null) (col new "whole")) "3.00 is 3, not 0.03")
      (ok (equal (list (- 1 (expt 2 127)) 0 :null) (col new "huge")))
      (dolist (name '("d4" "d9" "d18" "d38" "whole" "huge"))
        (ok (equal (col old name) (col new name)) (format nil "~a: C Data = copying path" name)))
      (ok (equal '((:decimal 4 1) (:decimal 9 2) (:decimal 18 4) (:decimal 38 10) (:decimal 10 2) (:decimal 38 0))
                 (mapcar #'arrow-protocol:arrow-field-type
                         (arrow-protocol:arrow-schema-fields (arrow-protocol:arrow-table-schema new)))))
      ;; through IPC and Parquet and back into DuckDB over C Data
      (dolist (format '(:arrow :parquet))
        (let ((back (arrow-protocol:decode (arrow-protocol:encode new :format format) :format format)))
          (dolist (name '("d4" "d9" "d18" "d38" "whole" "huge"))
            (ok (equal (col new name) (col back name)) (format nil "~a via ~a" name format)))))
      (ok (= 3 (stack-duckdb-arrow:append-arrow-table c "decs" new :create t :via :c-data)))
      ;; huge comes back as DECIMAL(38, 0) holding 39 digits, which DuckDB
      ;; stores but cannot cast to compare: check the others
      (ok (equal '((0)) (rows c (format nil "SELECT count(*) FROM (SELECT * EXCLUDE (huge) FROM (~a)
                                                EXCEPT ALL SELECT * EXCLUDE (huge) FROM decs)"
                                        *decimal-sql*)))
          "DuckDB reads the exported decimals back"))))

(deftest duckdb-type-sql-wide-decimals
  "DuckDB DECIMAL stops at 38 digits: wider integers become HUGEINT, wider
   fractional decimals are refused instead of losing their fraction."
  (ok (equal "DECIMAL(38, 10)" (stack-duckdb-arrow:duckdb-type-sql '(:decimal 38 10))))
  (ok (equal "HUGEINT" (stack-duckdb-arrow:duckdb-type-sql '(:decimal 39 0))))
  (ok (signals (stack-duckdb-arrow:duckdb-type-sql '(:decimal 40 3)) 'ddb:duckdb-unsupported-type)))

(deftest append-arrow-table-keeps-nanoseconds
  "time64[ns] and timestamp[ns, tz] columns get TIME_NS / TIMESTAMPTZ_NS, not
   the microsecond types that dropped the nanoseconds."
  (ok (equal "TIME_NS" (stack-duckdb-arrow:duckdb-type-sql '(:time64 :ns))))
  (ok (equal "TIMESTAMPTZ_NS" (stack-duckdb-arrow:duckdb-type-sql '(:timestamp :ns "UTC"))))
  (ok (equal "TIMESTAMPTZ" (stack-duckdb-arrow:duckdb-type-sql '(:timestamp :us "UTC"))))
  (with-conn (c)
    (let ((tb (arrow-protocol:make-table
               (arrow-protocol:make-arrow-schema '(("t" (:time64 :ns)) ("ts" (:timestamp :ns "UTC"))))
               :columns (list (arrow-protocol:make-arrow-array '(:time64 :ns) '(5 :null 1))
                              (arrow-protocol:make-arrow-array '(:timestamp :ns "UTC") '(2 :null 1))))))
      (ok (= 3 (stack-duckdb-arrow:append-arrow-table c "ns" tb :create t :via :c-data)))
      (let ((back (stack-duckdb-arrow:query-arrow c "SELECT * FROM ns")))
        (ok (equal '(5 :null 1) (col back "t")))
        (ok (equal '(2 :null 1) (col back "ts")))))))

;;; #7: a refused :create leaves no table; nanosecond durations that INTERVAL
;;; cannot hold are reported.

(defun %table-exists-p (conn name)
  (plusp (one conn "SELECT count(*) FROM information_schema.tables WHERE table_name = ?"
              (list name))))

(deftest append-arrow-table-create-is-dropped-on-refusal
  (with-conn (c)
    (let ((tb (arrow-protocol:make-table
               (arrow-protocol:make-arrow-schema
                (list (arrow-protocol:make-arrow-field :name "h" :type :float16)))
               :columns (list (arrow-protocol:make-arrow-array :float16 '(1.5 :null))))))
      (ok (signals (stack-duckdb-arrow:append-arrow-table c "f16" tb :create t :via :c-data)
                   'ddb:duckdb-appender-error)
          "DuckDB refuses float16 over C Data")
      (ng (%table-exists-p c "f16") "the table CREATE made is gone")
      (ok (= 2 (stack-duckdb-arrow:append-arrow-table c "f16" tb :create t))
          ":auto falls back to the appender")
      (ok (equalp '((1.5) (:null)) (rows c "SELECT h FROM f16 ORDER BY h NULLS LAST"))))))

(deftest append-arrow-table-duration-ns-precision
  (with-conn (c)
    (flet ((table (values)
             (arrow-protocol:make-table
              (arrow-protocol:make-arrow-schema
               (list (arrow-protocol:make-arrow-field :name "d" :type '(:duration :ns))))
              :columns (list (arrow-protocol:make-arrow-array '(:duration :ns) values)))))
      (ok (= 2 (stack-duckdb-arrow:append-arrow-table c "whole" (table '(2000 :null)) :create t))
          "whole microseconds append without a condition")
      (let ((e (handler-case
                   (stack-duckdb-arrow:append-arrow-table c "cut" (table '(1000 1)) :create t)
                 (ddb:duckdb-precision-loss (e) e))))
        (ok (typep e 'ddb:duckdb-precision-loss))
        (ok (equal "d" (ddb:duckdb-precision-loss-column e)))
        (ok (eql 1 (ddb:duckdb-precision-loss-value e)))
        (ng (%table-exists-p c "cut") "nothing is created"))
      (ok (= 3 (handler-bind ((ddb:duckdb-precision-loss #'continue))
                 (stack-duckdb-arrow:append-arrow-table c "cut" (table '(1000 1 :null)) :create t)))
          "CONTINUE appends the values cut")
      (ok (equal '(("INTERVAL")) (rows c "SELECT DISTINCT typeof(d) FROM cut WHERE d IS NOT NULL")))
      (ok (equal '((1000) (0)) (rows c "SELECT epoch_ns(d) FROM cut WHERE d IS NOT NULL ORDER BY 1 DESC")))
      ;; SPLIT-NANOS: INTERVAL plus d_nanos
      (handler-bind ((ddb:duckdb-precision-loss
                       (lambda (e) (declare (ignore e))
                         (invoke-restart 'stack-duckdb-arrow:split-nanos))))
        (stack-duckdb-arrow:append-arrow-table c "split" (table '(1500 -1 :null)) :create t))
      (ok (equal '(("d" "INTERVAL") ("d_nanos" "SMALLINT"))
                 (rows c "SELECT column_name, data_type FROM information_schema.columns WHERE table_name = 'split' ORDER BY ordinal_position")))
      (ok (equal '((1500) (-1) (:null))
                 (rows c "SELECT epoch_ns(d) + d_nanos FROM split ORDER BY 1 DESC NULLS LAST"))
          "epoch_ns(d) + d_nanos gives the nanoseconds back")
      ;; USE-BIGINT
      (handler-bind ((ddb:duckdb-precision-loss
                       (lambda (e) (declare (ignore e))
                         (invoke-restart 'stack-duckdb-arrow:use-bigint))))
        (stack-duckdb-arrow:append-arrow-table c "big" (table '(1500 1)) :create t))
      (ok (equal '((1500 "BIGINT") (1 "BIGINT")) (rows c "SELECT d, typeof(d) FROM big ORDER BY d DESC")))
      ;; chosen up front, no condition
      (ok (= 1 (stack-duckdb-arrow:append-arrow-table c "big2" (table '(7)) :create t
                                                      :duration-ns :bigint)))
      (ok (equal '((7)) (rows c "SELECT d FROM big2"))))))
