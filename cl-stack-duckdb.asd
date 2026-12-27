(defsystem "cl-stack-duckdb"
  :version "2.0.1.6"
  :description "DuckDB native overlays + thin CFFI over the stable DuckDB C API"
  :author "Nikolai Matiushev"
  :license "MIT"
  :defsystem-depends-on ("asdf-native")
  :depends-on ("uiop" "cffi" "float-features")
  :serial t
  :pathname "src"
  :components ((:file "package")
               ;; $CL_STACK_DUCKDB_NATIVE, native/ (overlay), lib/<os>-<arch>/ (checkout).
               (:native-library "duckdb" :env "CL_STACK_DUCKDB_NATIVE")
               (:native-library "cl_stack_duckdb_shim" :env "CL_STACK_DUCKDB_NATIVE")
               (:file "conditions")
               (:file "ffi")
               (:file "decode")
               (:file "api")
               (:file "appender"))
  :in-order-to ((test-op (test-op "cl-stack-duckdb/tests")))
  ;; Overlays: lib/<os>-<arch>/ per platform, from the :native-library components.
  :properties (:cl-repo (:provides ("cl-stack-duckdb"))))

(defsystem "cl-stack-duckdb/arrow"
  :description "cl-stack-duckdb results as arrow-protocol tables, and arrow tables into DuckDB"
  :depends-on ("cl-stack-duckdb" (:version "arrow-protocol" "0.4.2") "arrow-protocol/c-data"
               (:version "buffer-protocol" "0.2.0"))
  :pathname "src"
  :components ((:file "arrow")))

(defsystem "cl-stack-duckdb/tests"
  :depends-on ("cl-stack-duckdb" "cl-stack-duckdb/arrow" "arrow-protocol/c-data" "buffer-protocol"
               (:version "cl-stack-snappy" "1.3.1.5") (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2") "float-features")
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "api-test")
               (:file "types-test")
               (:file "appender-test")
               (:file "arrow-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
