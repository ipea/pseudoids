#' Hash size, hash type and backend (package options)
#'
#' The hash that [apply_actions()] writes is a keyed HMAC-SHA256, truncated and
#' stored as a `BLOB`. Three package options control it. They are options and
#' not function arguments on purpose: the first two change what is written, so
#' all bases that must be joined need the same values. Keeping the defaults is
#' the simplest way to guarantee that. Set them once for a whole project, not
#' per call. All options are listed in [package_options].
#'
#' | option | values | default |
#' |---|---|---|
#' | `pseudoids.bytes` | whole number from 10 to 32 | `16` |
#' | `pseudoids.output` | `"blob"` (raw bytes) or `"hex"` (text of `2 * bytes` characters) | `"blob"` |
#' | `pseudoids.backend` | `"auto"`, `"sql"` or `"crypto"`; same output, only speed differs | `"auto"` |
#'
#' @section BLOB or hex:
#' Keep the default `"blob"` for parquet and database tables: **it takes less
#' space on disk**. A 16-byte `BLOB` is half the size of the same hash written
#' as 32 hex characters, and a quarter of the 64 characters of a full SHA-256
#' hash in hex. Use `"hex"` when the output must be text, such as a CSV file,
#' which cannot hold raw bytes:
#'
#' ```r
#' options(pseudoids.output = "hex")   # before writing a CSV
#' ```
#'
#' @section Why 16 bytes, and the collision risk:
#' RFC 2104 allows truncating an HMAC and recommends keeping at least half of
#' the hash (16 bytes for SHA-256) and never fewer than 80 bits (10 bytes).
#' Truncation does not weaken the key; it only raises the chance that two
#' *different* values share a hash. That chance is about
#' `n^2 / 2^(8 * bytes + 1)` for `n` distinct values:
#'
#' | bytes | 2e8 distinct IDs | 1e9 distinct IDs |
#' |---|---|---|
#' | 10 (minimum) | ~2e-8 | ~4e-7 |
#' | 12 | ~2e-13 | ~6e-12 |
#' | 14 | ~4e-18 | ~1e-16 |
#' | 16 (default) | ~6e-23 | ~1.5e-21 |
#' | 32 (full) | negligible | negligible |
#'
#' Repeated rows of the same value never count: they are meant to match.
#'
#' @section The backend:
#' `"sql"` is the package's own HMAC written in core DuckDB SQL (always
#' available). `"crypto"` computes the same HMAC with `crypto`, a DuckDB
#' extension (an optional add-on of the database) published by a third party,
#' Query.Farm. It is about 25% faster on 100M rows with identical output. `"auto"`
#' (default) uses the extension only if it is **already loaded** on the
#' connection. The package never installs or loads it. To use it, install it
#' once and load it on each connection. These lines were tested on DuckDB 2.0 on
#' Windows Server; the versions it is published for are decided by Query.Farm:
#'
#' ```r
#' DBI::dbExecute(con, "SET allow_extension_repositories = 'allowed'")
#' DBI::dbGetQuery(con, "CREATE EXTENSION REPOSITORY IF NOT EXISTS query_farm
#'                       WITH PREFIX 'https://duckdb-extensions.query.farm'")
#' DBI::dbExecute(con, "INSTALL crypto FROM query_farm")   # once
#' DBI::dbExecute(con, "LOAD crypto FROM query_farm")      # each connection
#' ```
#'
#' @section Keep the values with the data:
#' The package does not store in the output how it was built. Record in the
#' metadata of your data lake, next to the dataset, a **reference** to the key
#' (its name and version, such as the Vault path, **never the key itself**) and
#' the values of the options.
#'
#' @name hash_format
NULL
