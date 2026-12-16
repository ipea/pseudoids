#' Register an `anon_hmac(x)` SQL macro on a DuckDB connection
#'
#' Creates a DuckDB MACRO that computes HMAC-SHA256 with the given key:
#' the pads are embedded in the macro body ONCE, so individual queries stay
#' clean (`SELECT anon_hmac(cpf) FROM ...`). dbplyr passes unknown function
#' calls straight through if you define a local R stub:
#'
#' ```r
#' register_hmac(con, key32)
#' anon_hmac <- function(x) stop("SQL-only; provided by register_hmac()")
#' tbl(con, "cad") |> mutate(cpf_anon = anon_hmac(cpf)) |> collect()
#' DBI::dbExecute(con, 'DROP MACRO "anon_hmac"')  # remove key material
#' ```
#'
#' SECURITY: the pads (hence the key) are recoverable from the macro
#' definition while it exists - same exposure class as embedding key hex in
#' query text. Drop the macro after materializing results.
#'
#' @param con a DuckDB (DBI) connection.
#' @param key raw vector or string; see [hmac_pads()].
#' @param name macro name (default `"anon_hmac"`).
#' @param validate run [hmac_check()] first (default TRUE).
#'
#' @return The macro name, invisibly.
#'
#' @examples
#' \dontrun{
#' register_hmac(con, key32, name = "anon_hmac")
#' }
#' @noRd
register_hmac <- function(con, key, name = "anon_hmac", validate = TRUE) {
  stopifnot(inherits(con, "DBIConnection"), is.character(name), length(name) == 1)
  pads <- hmac_pads(key)
  if (isTRUE(validate)) hmac_check(con, key)
  DBI::dbExecute(con, sprintf('CREATE OR REPLACE MACRO "%s"(x) AS %s',
                              gsub('"', '""', name), .hmac_sql_msg("x", pads)))
  invisible(name)
}
