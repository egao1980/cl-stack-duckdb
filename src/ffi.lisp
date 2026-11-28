(in-package #:cl-stack-duckdb)

;;; Thin CFFI over the stable DuckDB C API (duckdb.h, API 1.5.6 as shipped in
;;; DuckDB 2.0.1). Handles are opaque pointers. Functions that take
;;; duckdb_result by value go through the shim (cl_stack_duckdb_*), which
;;; receives a pointer to the result and the real function's address.
;;; duckdb_v2.h is not bound: its core is DUCKDB_V2_API_ALLOW_UNSTABLE in 2.0.1.

(defconstant +success+ 0)

(cffi:defctype idx :uint64)

(cffi:defcfun ("duckdb_library_version" %library-version) :string)
(cffi:defcfun ("duckdb_free" %free) :void (ptr :pointer))
(cffi:defcfun ("duckdb_vector_size" %vector-size) idx)

;;; config / database / connection
(cffi:defcfun ("duckdb_create_config" %create-config) :int (out :pointer))
(cffi:defcfun ("duckdb_set_config" %set-config) :int
  (config :pointer) (name :string) (option :string))
(cffi:defcfun ("duckdb_destroy_config" %destroy-config) :void (config :pointer))
(cffi:defcfun ("duckdb_open_ext" %open-ext) :int
  (path :string) (out-db :pointer) (config :pointer) (out-error :pointer))
(cffi:defcfun ("duckdb_close" %close) :void (db :pointer))
(cffi:defcfun ("duckdb_connect" %connect) :int (db :pointer) (out-conn :pointer))
(cffi:defcfun ("duckdb_disconnect" %disconnect) :void (conn :pointer))
(cffi:defcfun ("duckdb_interrupt" %interrupt) :void (conn :pointer))

;;; query / result
(cffi:defcfun ("duckdb_query" %query) :int
  (conn :pointer) (sql :pointer) (out-result :pointer))
(cffi:defcfun ("duckdb_destroy_result" %destroy-result) :void (result :pointer))
(cffi:defcfun ("duckdb_result_error" %result-error) :string (result :pointer))
(cffi:defcfun ("duckdb_result_error_type" %result-error-type) :int (result :pointer))
(cffi:defcfun ("duckdb_column_count" %column-count) idx (result :pointer))
(cffi:defcfun ("duckdb_column_name" %column-name) :pointer (result :pointer) (col idx))
(cffi:defcfun ("duckdb_column_logical_type" %column-logical-type) :pointer
  (result :pointer) (col idx))
(cffi:defcfun ("duckdb_rows_changed" %rows-changed) idx (result :pointer))

;;; prepared statements
(cffi:defcfun ("duckdb_prepare" %prepare) :int
  (conn :pointer) (sql :pointer) (out-stmt :pointer))
(cffi:defcfun ("duckdb_prepare_error" %prepare-error) :string (stmt :pointer))
(cffi:defcfun ("duckdb_destroy_prepare" %destroy-prepare) :void (stmt-ptr :pointer))
(cffi:defcfun ("duckdb_nparams" %nparams) idx (stmt :pointer))
(cffi:defcfun ("duckdb_clear_bindings" %clear-bindings) :int (stmt :pointer))
(cffi:defcfun ("duckdb_bind_null" %bind-null) :int (stmt :pointer) (i idx))
(cffi:defcfun ("duckdb_bind_boolean" %bind-boolean) :int (stmt :pointer) (i idx) (v :bool))
(cffi:defcfun ("duckdb_bind_int64" %bind-int64) :int (stmt :pointer) (i idx) (v :int64))
(cffi:defcfun ("duckdb_bind_double" %bind-double) :int (stmt :pointer) (i idx) (v :double))
(cffi:defcfun ("duckdb_bind_varchar_length" %bind-varchar-length) :int
  (stmt :pointer) (i idx) (v :pointer) (len idx))
(cffi:defcfun ("duckdb_bind_blob" %bind-blob) :int
  (stmt :pointer) (i idx) (data :pointer) (len idx))
(cffi:defcfun ("duckdb_execute_prepared" %execute-prepared) :int
  (stmt :pointer) (out-result :pointer))

;;; data chunks / vectors / logical types
(cffi:defcfun ("duckdb_data_chunk_get_size" %chunk-size) idx (chunk :pointer))
(cffi:defcfun ("duckdb_data_chunk_get_column_count" %chunk-column-count) idx (chunk :pointer))
(cffi:defcfun ("duckdb_data_chunk_get_vector" %chunk-vector) :pointer (chunk :pointer) (col idx))
(cffi:defcfun ("duckdb_destroy_data_chunk" %destroy-chunk) :void (chunk-ptr :pointer))
(cffi:defcfun ("duckdb_vector_get_data" %vector-data) :pointer (vec :pointer))
(cffi:defcfun ("duckdb_vector_get_validity" %vector-validity) :pointer (vec :pointer))
(cffi:defcfun ("duckdb_vector_get_column_type" %vector-type) :pointer (vec :pointer))
(cffi:defcfun ("duckdb_list_vector_get_child" %list-child) :pointer (vec :pointer))
(cffi:defcfun ("duckdb_list_vector_get_size" %list-size) idx (vec :pointer))
(cffi:defcfun ("duckdb_array_vector_get_child" %array-child) :pointer (vec :pointer))
(cffi:defcfun ("duckdb_struct_vector_get_child" %struct-child) :pointer (vec :pointer) (i idx))
(cffi:defcfun ("duckdb_get_type_id" %type-id) :int (type :pointer))
(cffi:defcfun ("duckdb_destroy_logical_type" %destroy-logical-type) :void (type-ptr :pointer))
(cffi:defcfun ("duckdb_decimal_scale" %decimal-scale) :uint8 (type :pointer))
(cffi:defcfun ("duckdb_decimal_internal_type" %decimal-internal-type) :int (type :pointer))
(cffi:defcfun ("duckdb_enum_internal_type" %enum-internal-type) :int (type :pointer))
(cffi:defcfun ("duckdb_enum_dictionary_value" %enum-dictionary-value) :pointer
  (type :pointer) (i idx))
(cffi:defcfun ("duckdb_list_type_child_type" %list-child-type) :pointer (type :pointer))
(cffi:defcfun ("duckdb_array_type_child_type" %array-child-type) :pointer (type :pointer))
(cffi:defcfun ("duckdb_array_type_array_size" %array-size) idx (type :pointer))
(cffi:defcfun ("duckdb_struct_type_child_count" %struct-child-count) idx (type :pointer))
(cffi:defcfun ("duckdb_struct_type_child_name" %struct-child-name) :pointer (type :pointer) (i idx))
(cffi:defcfun ("duckdb_struct_type_child_type" %struct-child-type) :pointer (type :pointer) (i idx))

;;; appender
(cffi:defcfun ("duckdb_appender_create" %appender-create) :int
  (conn :pointer) (schema :pointer) (table :string) (out :pointer))
(cffi:defcfun ("duckdb_appender_error" %appender-error) :string (app :pointer))
(cffi:defcfun ("duckdb_appender_flush" %appender-flush) :int (app :pointer))
(cffi:defcfun ("duckdb_appender_close" %appender-close) :int (app :pointer))
(cffi:defcfun ("duckdb_appender_destroy" %appender-destroy) :int (app-ptr :pointer))
(cffi:defcfun ("duckdb_appender_end_row" %appender-end-row) :int (app :pointer))
(cffi:defcfun ("duckdb_append_null" %append-null) :int (app :pointer))
(cffi:defcfun ("duckdb_append_bool" %append-bool) :int (app :pointer) (v :bool))
(cffi:defcfun ("duckdb_append_int64" %append-int64) :int (app :pointer) (v :int64))
(cffi:defcfun ("duckdb_append_double" %append-double) :int (app :pointer) (v :double))
(cffi:defcfun ("duckdb_append_varchar_length" %append-varchar-length) :int
  (app :pointer) (v :pointer) (len idx))
(cffi:defcfun ("duckdb_append_blob" %append-blob) :int (app :pointer) (data :pointer) (len idx))

;;; shim (by-value duckdb_result)
(cffi:defcfun ("cl_stack_duckdb_shim_abi" %shim-abi) :int)
(cffi:defcfun ("cl_stack_duckdb_shim_result_size" %shim-result-size) :size)
(cffi:defcfun ("cl_stack_duckdb_fetch_chunk" %shim-fetch-chunk) :pointer
  (fn :pointer) (result :pointer))
(cffi:defcfun ("cl_stack_duckdb_result_return_type" %shim-result-return-type) :int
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
