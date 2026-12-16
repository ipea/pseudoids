# internal: HMAC expression over an arbitrary SQL fragment (identifier, literal)
# `raw = TRUE` uses the fragment as-is (must evaluate to BLOB, e.g. from_hex());
# otherwise the fragment must be VARCHAR and is converted to its UTF-8 bytes via
# encode() - NOT (x)::BLOB, whose cast is escape-based and rejects non-ASCII.
.hmac_sql_msg <- function(msg_sql, pads, raw = FALSE) {
  if (length(pads$ipad) != 1 || length(pads$opad) != 1 ||
      !grepl("^[0-9a-f]{128}$", pads$ipad) || !grepl("^[0-9a-f]{128}$", pads$opad)) {
    stop("`pads` must be the list returned by hmac_pads()")
  }
  msg <- if (raw) sprintf("(%s)", msg_sql) else sprintf("encode(%s)", msg_sql)
  sprintf("sha256(from_hex('%s') || from_hex(sha256(from_hex('%s') || %s)))",
          pads$opad, pads$ipad, msg)
}

#' SQL expression computing HMAC-SHA256 of a column
#'
#' Emits a DuckDB SQL expression computing the true keyed HMAC-SHA256
#' (RFC 2104) of a column using only core DuckDB functions - no `crypt`
#' extension required (it has no Windows builds):
#'
#' ```
#' sha256(from_hex('<opad>') || from_hex(sha256(from_hex('<ipad>') || encode("col"))))
#' ```
#'
#' Composable inside any SELECT/VIEW; evaluation stays lazy in-engine (no data
#' pulled into R). Deterministic for a fixed key, so joins across bases/tables
#' survive hashing. NULL in -> NULL out; hashes are format-sensitive
#' ("123456.789-09" != "12345678909"), so normalize before hashing.
#'
#' @param col column name (character, length 1).
#' @param pads list produced by [hmac_pads()].
#' @param raw if TRUE, `col` already holds BLOB data and is used as-is;
#'   otherwise (default) the column is treated as VARCHAR and converted with
#'   `encode()` (UTF-8 bytes).
#'
#' @return Length-1 character: the SQL expression.
#'
#' @examples
#' \dontrun{
#' pads <- hmac_pads(key32)
#' hmac_sql("nu_cpf_pessoa", pads)
#' # glue into a view:
#' #   CREATE OR REPLACE VIEW cad_anon AS
#' #   SELECT * EXCLUDE (nu_cpf_pessoa), <expr> AS nu_cpf_pessoa_anon
#' #   FROM read_parquet('...')
#' }
#' @noRd
hmac_sql <- function(col, pads, raw = FALSE) {
  stopifnot(is.character(col), length(col) == 1, !is.na(col))
  .hmac_sql_msg(paste0('"', gsub('"', '""', col), '"'), pads, raw = raw)
}

#' Named HMAC-SHA256 SELECT fragments for several columns
#'
#' Convenience wrapper over [hmac_sql()] returning one `"<expr> AS \"<new>\"`
#' fragment per column, ready to `paste(collapse = ", ")` into a SELECT list.
#'
#' @param cols character vector of column names (no duplicates).
#' @param pads list produced by [hmac_pads()].
#' @param suffix suffix for the output column names.
#'
#' @return Named character vector: names are the new column names
#'   (`<col><suffix>`), values are the `expr AS "new"` SQL fragments.
#'
#' @examples
#' \dontrun{
#' exprs <- hmac_sql_exprs(c("nu_cpf_pessoa", "nu_nis_pessoa"), hmac_pads(key32))
#' sql <- sprintf("CREATE OR REPLACE VIEW cad_anon AS
#'                 SELECT * EXCLUDE (nu_cpf_pessoa, nu_nis_pessoa), %s
#'                 FROM read_parquet('%s')",
#'                paste(exprs, collapse = ", "), parquet_path)
#' DBI::dbExecute(con, sql)
#' }
#' @noRd
hmac_sql_exprs <- function(cols, pads, suffix = "_anon") {
  stopifnot(is.character(cols), length(cols) > 0, !anyNA(cols), !anyDuplicated(cols))
  new <- paste0(cols, suffix)
  exprs <- vapply(seq_along(cols), function(i) {
    sprintf('%s AS "%s"', hmac_sql(cols[i], pads), gsub('"', '""', new[i]))
  }, character(1), USE.NAMES = FALSE)
  stats::setNames(exprs, new)
}
