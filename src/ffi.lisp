(in-package #:cl-stack-duckdb)

;;; Thin CFFI over the stable DuckDB C API (duckdb.h, API 1.5.6 as shipped in
;;; DuckDB 2.0.1). Handles are opaque pointers. Functions that take
;;; duckdb_result by value go through the shim (cl_stack_duckdb_*), which
;;; receives a pointer to the result and the real function's address.
;;; duckdb_v2.h is not bound: its core is DUCKDB_V2_API_ALLOW_UNSTABLE in 2.0.1.

(defconstant +success+ 0)

(cffi:defctype idx :uint64)

;;; DuckDB computes with floats in the calling thread and in its worker
;;; threads, which inherit the floating-point mode of the thread that opened
;;; the database. SBCL (x86-64, Windows) runs Lisp with FP traps enabled, so
;;; an inexact or NaN intermediate in DuckDB raised SIGFPE in a worker thread
;;; and FLOATING-POINT-INVALID-OPERATION in the caller. Every entry point runs
;;; with all traps masked.
(defmacro defduckdb ((c-name lisp-name) return-type &body args)
  "CFFI:DEFCFUN of C-NAME as LISP-NAME, called with every FP trap masked."
  (let ((raw (intern (format nil "~a/RAW" (symbol-name lisp-name))))
        (names (mapcar #'first args)))
    `(progn
       (cffi:defcfun (,c-name ,raw) ,return-type ,@args)
       (declaim (inline ,lisp-name))
       (defun ,lisp-name ,names
         (float-features:with-float-traps-masked t (,raw ,@names))))))

(defduckdb ("duckdb_library_version" %library-version) :string)
(defduckdb ("duckdb_free" %free) :void (ptr :pointer))
(defduckdb ("duckdb_vector_size" %vector-size) idx)

;;; config / database / connection
(defduckdb ("duckdb_create_config" %create-config) :int (out :pointer))
(defduckdb ("duckdb_set_config" %set-config) :int
  (config :pointer) (name :string) (option :string))
(defduckdb ("duckdb_destroy_config" %destroy-config) :void (config :pointer))
(defduckdb ("duckdb_open_ext" %open-ext) :int
  (path :string) (out-db :pointer) (config :pointer) (out-error :pointer))
(defduckdb ("duckdb_close" %close) :void (db :pointer))
(defduckdb ("duckdb_connect" %connect) :int (db :pointer) (out-conn :pointer))
(defduckdb ("duckdb_disconnect" %disconnect) :void (conn :pointer))
(defduckdb ("duckdb_interrupt" %interrupt) :void (conn :pointer))

;;; query / result
(defduckdb ("duckdb_query" %query) :int
  (conn :pointer) (sql :pointer) (out-result :pointer))
(defduckdb ("duckdb_destroy_result" %destroy-result) :void (result :pointer))
(defduckdb ("duckdb_result_error" %result-error) :string (result :pointer))
(defduckdb ("duckdb_result_error_type" %result-error-type) :int (result :pointer))
(defduckdb ("duckdb_column_count" %column-count) idx (result :pointer))
(defduckdb ("duckdb_column_name" %column-name) :pointer (result :pointer) (col idx))
(defduckdb ("duckdb_column_logical_type" %column-logical-type) :pointer
  (result :pointer) (col idx))
(defduckdb ("duckdb_rows_changed" %rows-changed) idx (result :pointer))

;;; prepared statements
(defduckdb ("duckdb_prepare" %prepare) :int
  (conn :pointer) (sql :pointer) (out-stmt :pointer))
(defduckdb ("duckdb_prepare_error" %prepare-error) :string (stmt :pointer))
(defduckdb ("duckdb_destroy_prepare" %destroy-prepare) :void (stmt-ptr :pointer))
(defduckdb ("duckdb_nparams" %nparams) idx (stmt :pointer))
(defduckdb ("duckdb_clear_bindings" %clear-bindings) :int (stmt :pointer))
(defduckdb ("duckdb_bind_null" %bind-null) :int (stmt :pointer) (i idx))
(defduckdb ("duckdb_bind_boolean" %bind-boolean) :int (stmt :pointer) (i idx) (v :bool))
(defduckdb ("duckdb_bind_int64" %bind-int64) :int (stmt :pointer) (i idx) (v :int64))
(defduckdb ("duckdb_bind_double" %bind-double) :int (stmt :pointer) (i idx) (v :double))
(defduckdb ("duckdb_bind_varchar_length" %bind-varchar-length) :int
  (stmt :pointer) (i idx) (v :pointer) (len idx))
(defduckdb ("duckdb_bind_blob" %bind-blob) :int
  (stmt :pointer) (i idx) (data :pointer) (len idx))
(defduckdb ("duckdb_execute_prepared" %execute-prepared) :int
  (stmt :pointer) (out-result :pointer))

;;; data chunks / vectors / logical types
(defduckdb ("duckdb_data_chunk_get_size" %chunk-size) idx (chunk :pointer))
(defduckdb ("duckdb_data_chunk_get_column_count" %chunk-column-count) idx (chunk :pointer))
(defduckdb ("duckdb_data_chunk_get_vector" %chunk-vector) :pointer (chunk :pointer) (col idx))
(defduckdb ("duckdb_destroy_data_chunk" %destroy-chunk) :void (chunk-ptr :pointer))
(defduckdb ("duckdb_vector_get_data" %vector-data) :pointer (vec :pointer))
(defduckdb ("duckdb_vector_get_validity" %vector-validity) :pointer (vec :pointer))
(defduckdb ("duckdb_vector_get_column_type" %vector-type) :pointer (vec :pointer))
(defduckdb ("duckdb_list_vector_get_child" %list-child) :pointer (vec :pointer))
(defduckdb ("duckdb_list_vector_get_size" %list-size) idx (vec :pointer))
(defduckdb ("duckdb_array_vector_get_child" %array-child) :pointer (vec :pointer))
(defduckdb ("duckdb_struct_vector_get_child" %struct-child) :pointer (vec :pointer) (i idx))
(defduckdb ("duckdb_get_type_id" %type-id) :int (type :pointer))
(defduckdb ("duckdb_destroy_logical_type" %destroy-logical-type) :void (type-ptr :pointer))
(defduckdb ("duckdb_decimal_width" %decimal-width) :uint8 (type :pointer))
(defduckdb ("duckdb_decimal_scale" %decimal-scale) :uint8 (type :pointer))
(defduckdb ("duckdb_decimal_internal_type" %decimal-internal-type) :int (type :pointer))
(defduckdb ("duckdb_enum_internal_type" %enum-internal-type) :int (type :pointer))
(defduckdb ("duckdb_enum_dictionary_value" %enum-dictionary-value) :pointer
  (type :pointer) (i idx))
(defduckdb ("duckdb_list_type_child_type" %list-child-type) :pointer (type :pointer))
(defduckdb ("duckdb_map_type_key_type" %map-key-type) :pointer (type :pointer))
(defduckdb ("duckdb_map_type_value_type" %map-value-type) :pointer (type :pointer))
(defduckdb ("duckdb_array_type_child_type" %array-child-type) :pointer (type :pointer))
(defduckdb ("duckdb_array_type_array_size" %array-size) idx (type :pointer))
(defduckdb ("duckdb_struct_type_child_count" %struct-child-count) idx (type :pointer))
(defduckdb ("duckdb_struct_type_child_name" %struct-child-name) :pointer (type :pointer) (i idx))
(defduckdb ("duckdb_struct_type_child_type" %struct-child-type) :pointer (type :pointer) (i idx))

;;; appender
(defduckdb ("duckdb_appender_create" %appender-create) :int
  (conn :pointer) (schema :pointer) (table :string) (out :pointer))
(defduckdb ("duckdb_appender_error" %appender-error) :string (app :pointer))
(defduckdb ("duckdb_appender_flush" %appender-flush) :int (app :pointer))
(defduckdb ("duckdb_appender_close" %appender-close) :int (app :pointer))
(defduckdb ("duckdb_appender_destroy" %appender-destroy) :int (app-ptr :pointer))
(defduckdb ("duckdb_appender_end_row" %appender-end-row) :int (app :pointer))
(defduckdb ("duckdb_append_null" %append-null) :int (app :pointer))
(defduckdb ("duckdb_append_bool" %append-bool) :int (app :pointer) (v :bool))
(defduckdb ("duckdb_append_int64" %append-int64) :int (app :pointer) (v :int64))
(defduckdb ("duckdb_append_double" %append-double) :int (app :pointer) (v :double))
(defduckdb ("duckdb_append_varchar_length" %append-varchar-length) :int
  (app :pointer) (v :pointer) (len idx))
(defduckdb ("duckdb_append_blob" %append-blob) :int (app :pointer) (data :pointer) (len idx))

;;; Arrow C Data Interface (stable since C API 1.5.6). Arrow structs are
;;; plain pointers here; arrow-protocol/c-data defines their layout.
(defduckdb ("duckdb_result_get_arrow_options" %result-arrow-options) :pointer (result :pointer))
(defduckdb ("duckdb_connection_get_arrow_options" %connection-arrow-options) :void
  (conn :pointer) (out :pointer))
(defduckdb ("duckdb_destroy_arrow_options" %destroy-arrow-options) :void (options-ptr :pointer))
(defduckdb ("duckdb_to_arrow_schema" %to-arrow-schema) :pointer
  (options :pointer) (types :pointer) (names :pointer) (count idx) (out-schema :pointer))
(defduckdb ("duckdb_data_chunk_to_arrow" %chunk-to-arrow) :pointer
  (options :pointer) (chunk :pointer) (out-array :pointer))
(defduckdb ("duckdb_schema_from_arrow" %schema-from-arrow) :pointer
  (conn :pointer) (schema :pointer) (out-converted :pointer))
(defduckdb ("duckdb_data_chunk_from_arrow" %chunk-from-arrow) :pointer
  (conn :pointer) (array :pointer) (converted :pointer) (out-chunk :pointer))
(defduckdb ("duckdb_destroy_arrow_converted_schema" %destroy-converted-schema) :void
  (converted-ptr :pointer))
(defduckdb ("duckdb_append_data_chunk" %append-data-chunk) :int (app :pointer) (chunk :pointer))
(defduckdb ("duckdb_error_data_has_error" %error-data-has-error) :bool (error-data :pointer))
(defduckdb ("duckdb_error_data_message" %error-data-message) :string (error-data :pointer))
(defduckdb ("duckdb_destroy_error_data" %destroy-error-data) :void (error-data-ptr :pointer))

;;; shim (by-value duckdb_result)
(defduckdb ("cl_stack_duckdb_shim_abi" %shim-abi) :int)
(defduckdb ("cl_stack_duckdb_shim_result_size" %shim-result-size) :size)
(defduckdb ("cl_stack_duckdb_fetch_chunk" %shim-fetch-chunk) :pointer
  (fn :pointer) (result :pointer))
(defduckdb ("cl_stack_duckdb_result_return_type" %shim-result-return-type) :int
  (fn :pointer) (result :pointer))

(defun %function-pointer (name)
  (or (cffi:foreign-symbol-pointer name)
      (error 'duckdb-error :message (format nil "~a not found in libduckdb" name))))

(defun library-version ()
  "DuckDB library version string, e.g. \"v2.0.1\"."
  (%library-version))

(defconstant +shim-abi+ 1)

(defun %check-shim ()
  (let ((abi (%shim-abi)))
    (unless (= abi +shim-abi+)
      (error 'duckdb-error
             :message (format nil "cl_stack_duckdb_shim ABI ~a, expected ~a" abi +shim-abi+)))))

(%check-shim)
