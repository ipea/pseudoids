#' Hash identifier columns in place, lazily
#'
#' Replaces the values of the given identifier columns with their keyed
#' HMAC-SHA256 hash, keeping the same column name and position. `x` is a
#' DuckDB-backed lazy (`dbplyr`) table: the HMAC expression travels into the
#' SQL and is evaluated in-engine on collect/execute, still one single query
#' over the source (e.g. one parquet scan). Compose freely with other dplyr
#' verbs:
#'
#' ```r
#' tbl(con, "people") |>
#'   hash_columns(c(cpf, nis), key = key32) |>
#'   collect()
#' ```
#'
#' The hash is a `BLOB` of 16 bytes by default; its size and type are package
#' options, documented with the collision-risk table in [hash_format].
#'
#' @param x a lazy table (`dbplyr` tbl) over a DuckDB connection, or a DBI
#'   connection itself (then `name` is required
#'   and the table/view is wrapped). An Arrow `Dataset`/`Table`/`RecordBatch`/
#'   query is not accepted directly - the HMAC-SHA256 construction is raw
#'   DuckDB SQL with no Arrow-native equivalent, so bridge it into DuckDB
#'   yourself first with `x |> arrow::to_duckdb() |> hash_columns(...)`
#'   (zero-copy, via the Arrow C Data Interface).
#' @param cols columns to hash: tidyselect syntax (bare names, `c(cpf,
#'   nis)`, tidyselect helpers such as `starts_with()`/`where()`) or a
#'   character vector of column names. Supported types: any VARCHAR,
#'   integer-family (`TINYINT`..`HUGEINT`/`UBIGINT`) or `DOUBLE`/`FLOAT`/`DECIMAL`
#'   column, checked against DuckDB's own catalog. A decimal column is hashed
#'   through `BIGINT` (never text, so `123.0` hashes like `123`); a fractional
#'   or >= 2^53 value becomes `NULL` (count them with [normalization_report()]). Anything else (dates, ...) must be cast explicitly
#'   first, or given a `types` normalizer (`"date"`).
#' @param key raw vector or string; see [hmac_pads()].
#' @param name table/view name - required when `x` is a DBI connection.
#' @param types optional named character vector (column -> `"cpf"`, `"cnpj"`,
#'   `"cnpj_base"`, `"cei"`, `"nis"`, `"name"`, `"org_name"` or `"date"`): normalize that column to one canonical text form
#'   before hashing, so e.g. a BIGINT CPF and `"123.456.789-09"` give the same
#'   hash. Columns without a type are hashed exactly as stored. Lazy tables
#'   only. See [normalization] for the rules.
#' @param formats optional named character vector (column -> strptime format,
#'   e.g. `"%d/%m/%Y"`), required for `"date"` columns stored as text or
#'   integers. `DATE` and `TIMESTAMP` columns need none.
#'
#' @param digits optional named integer vector (column -> number of check digits to cut), required for columns with
#'   type `"ident_raiz"` and only for them.
#'
#' @return `x` with the selected columns' values replaced by their hash
#'   (same column names, same positions).
#'
#' @examples
#' \dontrun{
#' key32 <- openssl::rand_bytes(32)
#' tbl(con, "jobs") |>
#'   hash_columns(c(nis, cnpj), key = key32)
#'
#' # connection + table-name style
#' tbl_hashed <- hash_columns(con, nis, key = key32, name = "jobs")
#' }
#' @noRd
hash_columns <- function(x, cols, key, name = NULL, types = NULL, formats = NULL, digits = NULL) {
  cols_quo <- rlang::enquo(cols)
  fmt_opts <- .hash_settings()

  if (inherits(x, "DBIConnection")) {
    if (is.null(name)) stop("when `x` is a DBI connection, `name` (table/view) is required")
    x <- dplyr::tbl(x, name)
  }

  # Arrow Datasets/Tables/RecordBatches/queries don't inherit `tbl_lazy` and
  # aren't indexable with `[[` like a data.frame (they're R6/environment
  # objects under the hood - `x[[col]]` on one silently returns NULL instead
  # of erroring). hmac_sql()'s HMAC construction is raw DuckDB SQL text
  # spliced in via dbplyr::sql() - it has no equivalent as an Arrow compute
  # expression, so there's no way to run it lazily on Arrow's own (Acero)
  # engine. Bridging into DuckDB via arrow::to_duckdb() would work (zero-copy,
  # via the Arrow C Data Interface), but that's an engine-substitution
  # decision - which connection, what threading/memory settings, whether
  # upstream Arrow-side filter pushdown still applies the same way - that
  # belongs to the caller, not something this function should choose
  # silently. Same principle as the non-DuckDB-connection check below: fail
  # loud with instructions, don't make the call on the user's behalf.
  if (inherits(x, c("Dataset", "ArrowObject", "arrow_dplyr_query"))) {
    stop(
      "hash_columns() doesn't accept an Arrow Dataset/Table/RecordBatch/query directly ",
      "- its HMAC-SHA256 construction is DuckDB-specific SQL with no Arrow-native ",
      "equivalent.\n",
      "Bridge it into DuckDB yourself first (zero-copy, via the Arrow C Data Interface):\n",
      "  x |> arrow::to_duckdb() |> hash_columns(cols, key = key)"
    )
  }

  if (!inherits(x, "tbl_lazy")) {
    stop("hash_columns() works on a lazy DuckDB table; got `",
         paste(class(x), collapse = "/"), "`.
",
         "  Register a data.frame in DuckDB first, e.g. ",
         "dplyr::tbl(con, \"name\") after DBI::dbWriteTable(con, \"name\", df).")
  }

  # column-name resolution (tidyselect) always goes through a 0-row collect:
  # cheap for a lazy tbl (pushes down LIMIT 0, no real rows touched); also
  # gives real typed vectors for tidyselect helpers like where(is.character).
  schema <- dplyr::collect(utils::head(x, 0L))
  pos <- tidyselect::eval_select(cols_quo, data = schema)
  if (length(pos) == 0) stop("`cols` matched no columns")
  cols_chr <- colnames(schema)[pos]
  norm <- .check_norm_args(types, formats, cols_chr, digits)

  con <- dbplyr::remote_con(x)
  if (!inherits(con, "duckdb_connection")) {
    stop("hash_columns()'s in-engine SQL path only supports DuckDB connections; got a `",
         paste(class(con), collapse = "/"), "` connection.")
  }

  types <- .sql_types(x)
  .check_plain_types(setdiff(cols_chr, names(norm$types)), types)

  backend <- .hmac_backend(con)
  exprs <- lapply(cols_chr, function(col) {
    type <- if (col %in% names(norm$types)) norm$types[[col]] else NA_character_
    fmt <- if (col %in% names(norm$formats)) norm$formats[[col]] else NULL
    dg <- if (col %in% names(norm$digits)) norm$digits[[col]] else NULL
    msg_sql <- .hash_msg_sql(col, types[[col]], type, fmt, dg)
    dbplyr::sql(.truncate_hash(.hmac_expr(con, key, msg_sql, backend), fmt_opts$bytes, fmt_opts$output))
  })
  names(exprs) <- cols_chr
  x <- dplyr::mutate(x, !!!exprs)

  x
}

.quote_ident <- function(col) paste0('"', gsub('"', '""', col), '"')

# internal: column types of a lazy table. Read from DuckDB's own catalog
# (DESCRIBE), not from the R class the driver collects a column as: e.g. BIGINT
# collects to R `numeric`, indistinguishable from a genuine DOUBLE column.
# DESCRIBE does not execute the query body, so it stays cheap.
.sql_types <- function(x) {
  desc <- DBI::dbGetQuery(dbplyr::remote_con(x), paste0("DESCRIBE ", dbplyr::sql_render(x)))
  if (!all(c("column_name", "column_type") %in% names(desc))) {
    stop("unexpected DESCRIBE output on this DuckDB build (columns: ",
         paste(names(desc), collapse = ", "), ") - can't determine column types safely.")
  }
  stats::setNames(toupper(desc$column_type), desc$column_name)
}

# internal: stop if a column hashed without a normalization type has a SQL type
# that has no canonical text form
.check_plain_types <- function(cols, types) {
  ok <- c("VARCHAR", .int_sql_types)
  # %in% (not ==) so an unmatched/NA type is treated as unsupported
  bad <- cols[!(types[cols] %in% ok | vapply(types[cols], .is_float_type, logical(1)))]
  if (length(bad)) {
    stop(sprintf(
      "unsupported column type(s) for hashing: %s\n  supported: VARCHAR, integer types (TINYINT..HUGEINT/UBIGINT) and DOUBLE/FLOAT/DECIMAL (whole numbers)\n  cast unsupported columns first, e.g. mutate(x, %s = sql(\"CAST(%s AS VARCHAR)\"))",
      paste(sprintf("%s (%s)", bad, types[bad]), collapse = ", "), bad[1], bad[1]))
  }
}

# internal: SQL text (VARCHAR) of the message that gets hashed for one column
.hash_msg_sql <- function(col, sql_type, type = NA_character_, format = NULL, digits = NULL) {
  # normalized text (NULL when invalid) replaces the raw column as the message
  if (!is.na(type)) return(.norm_sql(type, col, sql_type, format, digits))
  ident <- .quote_ident(col)
  if (sql_type == "VARCHAR") return(ident)
  # floating point: whole number -> BIGINT -> text; never CAST(double AS VARCHAR) ("123.0")
  if (.is_float_type(sql_type)) ident <- .float_to_int_sql(ident, sql_type)
  sprintf("CAST(%s AS VARCHAR)", ident)
}
