# internal: RFC 4231 official HMAC-SHA-256 vectors used by hmac_check()
.RFC4231 <- list(
  list(id = "TC1", key = as.raw(rep(0x0b, 20)),
       msg_sql = "'Hi There'",
       want = "b0344c61d8db38535ca8afceaf0bf12b881dc200c9833da726e9376c2e32cff7"),
  list(id = "TC2", key = "Jefe",
       msg_sql = "'what do ya want for nothing?'",
       want = "5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843"),
  list(id = "TC6", key = as.raw(rep(0xaa, 131)),
       msg_sql = "'Test Using Larger Than Block-Size Key - Hash Key First'",
       want = "60e431591ee0b67f0d8a26aacbf5b77f8e0bc6213728c5140546040f0ee37f54")
)

#' Validate the HMAC-SHA256 SQL composition on a live connection
#'
#' Runtime guard: runs official RFC 4231 test vectors through the connection
#' (this validates the SQL composition on YOUR DuckDB build - the reason this
#' package exists is that builds differ per platform) and, when `key` is
#' supplied and a referee package is available, cross-checks a user-keyed
#' value against `openssl::sha256()` / `digest::hmac()` (independent C
#' implementations). Stops on any mismatch; returns `TRUE` invisibly on
#' success. Called automatically by `register_hmac(validate = TRUE)`.
#'
#' @param con a DuckDB (DBI) connection.
#' @param key optional raw vector or string; enables the referee comparison.
#' @param backend `"sql"` or `"crypto"`; default follows option `pseudoids.backend`.
#'
#' @return `TRUE` invisibly; errors (stops) on any failure.
#'
#' @examples
#' \dontrun{
#' con <- DBI::dbConnect(duckdb::duckdb())
#' hmac_check(con, key32)   # once per session - fail fast on odd builds
#' }
#' @noRd
hmac_check <- function(con, key = NULL, backend = .hmac_backend(con)) {
  stopifnot(inherits(con, "DBIConnection"))
  for (tc in .RFC4231) {
    got <- DBI::dbGetQuery(
      con, sprintf("SELECT %s AS v", .hmac_expr(con, tc$key, tc$msg_sql, backend)))$v
    if (!identical(as.character(got), tc$want)) {
      stop(sprintf("HMAC SQL check FAILED on this connection (%s)\n  got : %s\n  want: %s",
                   tc$id, got, tc$want))
    }
  }
  if (!is.null(key)) {
    key_raw <- .key_raw(key)
    probe <- "12345678909"
    got <- DBI::dbGetQuery(
      con, sprintf("SELECT %s AS v", .hmac_expr(con, key, sprintf("'%s'", probe), backend)))$v
    want <- if (requireNamespace("openssl", quietly = TRUE)) {
      paste0(sprintf("%02x", as.integer(
        openssl::sha256(charToRaw(enc2utf8(probe)), key = key_raw))), collapse = "")
    } else if (requireNamespace("digest", quietly = TRUE)) {
      digest::hmac(key_raw, charToRaw(enc2utf8(probe)), algo = "sha256", serialize = FALSE)
    } else {
      return(invisible(TRUE))  # vectors passed; no independent referee available
    }
    if (!identical(as.character(got), want)) {
      stop("HMAC user-key probe FAILED: DuckDB SQL != reference implementation\n",
           "  got : ", got, "\n  want: ", want)
    }
  }
  invisible(TRUE)
}
