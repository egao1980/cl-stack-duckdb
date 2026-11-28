/* cl-stack-duckdb shim: the stable DuckDB C API passes duckdb_result (48 bytes)
 * by value to a few functions. CFFI has no by-value structs without libffi,
 * so these wrappers take a pointer and call the real function through a
 * pointer the Lisp side passes in. Compiled against duckdb.h for the types
 * only; not linked against libduckdb (no rpath / import library). */
#include "duckdb.h"

#if defined(_WIN32)
#define SHIM_API __declspec(dllexport)
#else
#define SHIM_API __attribute__((visibility("default")))
#endif

typedef duckdb_data_chunk (*fetch_chunk_fn)(duckdb_result);
typedef duckdb_result_type (*return_type_fn)(duckdb_result);
typedef duckdb_statement_type (*statement_type_fn)(duckdb_result);

SHIM_API int cl_stack_duckdb_shim_abi(void) { return 1; }

SHIM_API size_t cl_stack_duckdb_shim_result_size(void) { return sizeof(duckdb_result); }

SHIM_API duckdb_data_chunk cl_stack_duckdb_fetch_chunk(void *fn, duckdb_result *result) {
	return ((fetch_chunk_fn)fn)(*result);
}

SHIM_API int cl_stack_duckdb_result_return_type(void *fn, duckdb_result *result) {
	return (int)((return_type_fn)fn)(*result);
}

SHIM_API int cl_stack_duckdb_result_statement_type(void *fn, duckdb_result *result) {
	return (int)((statement_type_fn)fn)(*result);
}
