(defpackage #:cl-stack-duckdb
  (:use #:cl)
  (:nicknames #:stack-duckdb)
  (:export #:library-version
           #:*temporal-format*
           ;; conditions
           #:duckdb-error
           #:duckdb-error-message
           #:duckdb-error-type
           #:duckdb-open-error
           #:duckdb-query-error
           #:duckdb-query-error-sql
           #:duckdb-appender-error
           #:duckdb-precision-loss
           #:duckdb-precision-loss-column
           #:duckdb-precision-loss-value
           #:duckdb-unsupported-type
           #:duckdb-unsupported-type-name
           ;; database / connection
           #:database
           #:open-database
           #:close-database
           #:with-database
           #:connection
           #:open-connection
           #:close-connection
           #:with-open-connection
           #:interrupt
           ;; statements / results
           #:query
           #:prepare
           #:prepared-statement
           #:bind-parameters
           #:execute-prepared
           #:close-statement
           #:execute
           #:result
           #:result-column-count
           #:result-column-names
           #:result-column-types
           #:result-return-type
           #:result-rows-changed
           #:fetch-chunk
           #:destroy-result
           #:with-result
           #:chunk
           #:chunk-row-count
           #:chunk-column-count
           #:chunk-column-values
           #:destroy-chunk
           #:do-chunks
           #:map-result-rows
           ;; appender
           #:appender
           #:open-appender
           #:append-row
           #:flush-appender
           #:close-appender
           #:with-appender))
