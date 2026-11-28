# cl-stack-duckdb

MIT. Ships **DuckDB** (`libduckdb`) as [cl-repository](https://github.com/egao1980/cl-repository)
platform overlays, plus a thin CFFI binding of the stable DuckDB C API. The
sql-protocol driver is `sql-backend-duckdb` (separate repo).

| | |
|--|--|
| ASDF | `cl-stack-duckdb` (nick `stack-duckdb`) |
| GHCR | `ghcr.io/egao1980/cl-systems/cl-stack-duckdb:<duckdb-ver>.<rev>` |
| Tracks | [egao1980/cl-stack#477](https://github.com/egao1980/cl-stack/issues/477) |
| Upstream | [duckdb/duckdb](https://github.com/duckdb/duckdb) **v2.0.1**, `duckdb.h` (C API 1.5.6) |

## Use

```lisp
(asdf:load-system "cl-stack-duckdb")

(stack-duckdb:with-database (db)                         ; :path "x.duckdb" for a file
  (stack-duckdb:with-open-connection (c db)
    (stack-duckdb:with-result (r (stack-duckdb:execute c "SELECT ?::INTEGER + 1 AS n" '(41)))
      (stack-duckdb:map-result-rows #'print r))         ; #(42)
    ;; columnar: one simple-vector per column per chunk (≤ 2048 rows)
    (stack-duckdb:with-result (r (stack-duckdb:query c "SELECT * FROM read_parquet('big.parquet')"))
      (stack-duckdb:do-chunks (chunk r)
        (stack-duckdb:chunk-column-values chunk 0)))
    ;; bulk load
    (stack-duckdb:with-appender (a c "events")
      (stack-duckdb:append-row a (list 1 "click" 0.5d0)))))
```

## Arrow

`cl-stack-duckdb/arrow` (adds `arrow-protocol`) moves tables between DuckDB and [arrow-protocol](https://github.com/egao1980/arrow-protocol):

```lisp
(asdf:load-system "cl-stack-duckdb/arrow")
(let ((tb (stack-duckdb-arrow:query-arrow conn "SELECT * FROM read_parquet('events/*.parquet')")))
  (arrow-protocol:encode tb :format :arrow)                       ; IPC file
  (stack-duckdb-arrow:append-arrow-table conn "copy" tb :create t)) ; back into DuckDB
```

- `query-arrow conn sql &optional params &key storage` / `result-to-arrow`: one record batch per data chunk. DECIMAL keeps precision and scale, HUGEINT is `decimal(38, 0)` (as in DuckDB's own Arrow export, so values up to 2^127 − 1 have 39 digits; arrow-protocol does not check the precision of read data), DATE `date32`, TIME `time64 µs`, TIMESTAMP* `timestamp` in its unit (TIMESTAMPTZ as UTC), ENUM and UUID `utf8`, INTERVAL a struct (months, days, micros); LIST / ARRAY → `list`, STRUCT, MAP.
- **Arrow C Data Interface** ([arrow-protocol/c-data](https://github.com/egao1980/arrow-protocol)): each chunk goes through `duckdb_data_chunk_to_arrow` and is imported without a copy in Lisp. DuckDB's own conversion copies the chunk once (its `ArrowAppender` writes Arrow buffers it owns), so the cost is *one copy inside DuckDB, zero in Lisp*; the data chunk is destroyed right after. Integers, floats, DATE, TIME, TIMESTAMP*, BOOLEAN, VARCHAR and BLOB take this path; DECIMAL and HUGEINT are read from DuckDB's decimal128 buffer into exact rationals (the decimal's value, arrow-protocol 0.4); UUID, ENUM, INTERVAL and nested columns are decoded as before.
  - `storage :lisp` (default): columns copied once more into Lisp vectors, nothing to release.
  - `storage :foreign`, `with-query-arrow ((tb conn sql &optional params) …)`: zero-copy columns over DuckDB's buffers (`buffer-kind` `:foreign`); DuckDB's release runs once per chunk when the table is released (`arrow-protocol:release-arrow`, or the scope exit).
  - Streaming: `do-arrow-batches ((batch conn sql &optional params) …)`, `map-result-batches fn result &key storage release` — one zero-copy batch per chunk, released after the body.
  - `*c-data*` NIL restores the 2.0.1.2 path (a memcpy straight from the vectors).
- `append-arrow-table conn table arrow-table &key create via`: `:auto` (default) exports each batch over the C Data Interface (`duckdb_schema_from_arrow`, `duckdb_data_chunk_from_arrow`, `duckdb_append_data_chunk`, one vector-size slice at a time): foreign / static buffers are shared, Lisp vectors are copied once per batch into aligned foreign memory, DuckDB references fixed-width buffers in place and its appender copies into the table. If DuckDB refuses the schema or the first rows it falls back to the row appender (flat) or a Parquet file (`read_parquet`, nested). `:via :c-data | :appender | :parquet` forces one. `duckdb-type-sql` maps an Arrow type to the DuckDB column type.
- Through sql-protocol: `(stack-duckdb-arrow:query-arrow (sql-protocol:raw-connection c) sql)`.

1M rows (BIGINT, DOUBLE with 10% NULL, VARCHAR), SBCL 2.6.9 arm64, time / bytes consed:

| | 2.0.1.2 | C Data |
|--|--|--|
| `query-arrow` (Lisp storage) | 0.029 s / 79 MB | 0.013 s / 32 MB |
| `query-arrow :storage :foreign` / `do-arrow-batches` | — | 0.009 s / 1 MB |
| `append-arrow-table` | 0.43 s / 141 MB (appender) | 0.030 s / 5 MB (Lisp table), 0.027 s / 2 MB (foreign table) |

## Values

| DuckDB | Lisp |
|--|--|
| NULL | `:null` |
| BOOLEAN | `t` / `nil` (bind/append FALSE as `:false`; `nil` binds NULL) |
| integers, HUGEINT, UHUGEINT | integer |
| FLOAT / DOUBLE | `single-float` / `double-float` |
| DECIMAL | exact rational |
| VARCHAR / BLOB / UUID | string / `(unsigned-byte 8)` vector / string |
| DATE, TIME, TIMESTAMP* | ISO string; `*temporal-format*` `:raw` → days or units since epoch |
| INTERVAL | `(:months m :days d :micros u)` |
| LIST / ARRAY | list |
| STRUCT / MAP | alist `(name . value)` / `(key . value)` |
| ENUM | string |

Other types signal `duckdb-unsupported-type` with a `use-value` restart.
Columns are boxed simple-vectors; for typed or zero-copy columns use
`cl-stack-duckdb/arrow` (above).

## Natives

`(:native-library …)` loads `libduckdb` and `libcl_stack_duckdb_shim` from
`$CL_STACK_DUCKDB_NATIVE`, the overlay's `native/`, or `lib/<os>-<arch>/`.
The shim (≈30 lines of C, [shim/](shim/)) exists because `duckdb_fetch_chunk`
takes `duckdb_result` by value; it is compiled against `duckdb.h` only and
calls libduckdb through a function pointer, so it links nothing.
`duckdb_v2.h` is not bound: its core is `DUCKDB_V2_API_ALLOW_UNSTABLE` in 2.0.1.

| OS | Arch | Runner |
|----|------|--------|
| linux | amd64 / arm64 | `ubuntu-latest` / `ubuntu-24.04-arm` |
| darwin | arm64 | `macos-latest` |
| windows | amd64 | `windows-latest` |

Checkout: `./scripts/fetch-duckdb.sh` (pinned sha256 in `scripts/duckdb.sha256`, needs cmake + a C compiler) → `lib/<os>-<arch>/`, then `cl-repo test`.
