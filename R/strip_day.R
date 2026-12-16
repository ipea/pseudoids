#' Reduce date-like columns to month/year precision
#'
#' Replaces the selected date-like columns' values with their `"YYYY-MM"`
#' text equivalent (e.g. `"1987-12"`), in place (same column name, same
#' position), on a DuckDB lazy `dbplyr` table. The output is always
#' VARCHAR, even if the input was a native `DATE`/`TIMESTAMP` column - a
#' `DATE` with the day forced to `01` still looks like a real, precise date
#' to anything downstream; `"YYYY-MM"` text has no day component at all, so
#' the reduced precision is self-evident from the value's shape.
#'
#' `DATE` and `TIMESTAMP` columns need nothing else. Text (`VARCHAR`) and
#' integer columns need their date format in `formats`, e.g. `"%d/%m/%Y"` or
#' `"%Y%m%d"` (DuckDB `strptime` syntax): the package never guesses the order
#' of day and month, because `05/03/2024` means different dates in different
#' bases. A value that does not match the format becomes `NULL` (it is not an
#' error), so count them with [normalization_report()] if it matters.
#'
#' @param x a lazy table (`dbplyr` tbl) over a DuckDB connection.
#' @param cols columns to reduce: tidyselect syntax (bare names, `c(a, b)`,
#'   tidyselect helpers) or a character vector of column names.
#' @param formats named character vector, column -> strptime format, for the
#'   text/integer columns among `cols`.
#' @param out `strftime` format of the result: `"%Y-%m"` (default) or `"%Y"`.
#'
#' @return `x` with the selected columns' values replaced by `"YYYY-MM"`
#'   text (same column names, same positions).
#'
#' @examples
#' \dontrun{
#' tbl(con, "people") |> strip_day(birth_date)   # DATE column
#' tbl(con, "people") |> strip_day(birth_txt, formats = c(birth_txt = "%d/%m/%Y"))
#' }
#' @noRd
strip_day <- function(x, cols, formats = NULL, out = "%Y-%m") {
  cols_quo <- rlang::enquo(cols)

  if (!inherits(x, "tbl_lazy")) {
    stop("strip_day() works on a lazy DuckDB table; got `",
         paste(class(x), collapse = "/"), "`.")
  }
  schema <- dplyr::collect(utils::head(x, 0L))
  pos <- tidyselect::eval_select(cols_quo, data = schema)
  if (length(pos) == 0) stop("`cols` matched no columns")
  cols_chr <- colnames(schema)[pos]

  con <- dbplyr::remote_con(x)
  if (!inherits(con, "duckdb_connection")) {
    stop("strip_day()'s in-engine SQL path only supports DuckDB connections; got a `",
         paste(class(con), collapse = "/"), "` connection.")
  }
  if (length(formats) && (is.null(names(formats)) || !all(names(formats) %in% cols_chr))) {
    stop("`formats` must be a named character vector whose names are among the selected columns")
  }

  # type from DuckDB's own catalog, not the R class the driver collects a
  # column as - see the DESCRIBE comment in R/hash_columns.R for why
  types_df <- DBI::dbGetQuery(con, paste0("DESCRIBE ", dbplyr::sql_render(x)))
  types <- stats::setNames(toupper(types_df$column_type), types_df$column_name)

  exprs <- lapply(cols_chr, function(col) {
    ident <- paste0('"', gsub('"', '""', col), '"')
    fmt <- if (col %in% names(formats)) formats[[col]] else NULL
    dbplyr::sql(.date_part_sql(ident, types[[col]], fmt, col, out))
  })
  names(exprs) <- cols_chr
  dplyr::mutate(x, !!!exprs)
}
