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
Columns are boxed simple-vectors; zero-copy Arrow is
[arrow-protocol#8](https://github.com/egao1980/arrow-protocol/issues/8).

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
