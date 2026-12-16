# Helpers for the BLOB hash output.

# A collected BLOB column is a plain list of raw vectors; SQL NULL arrives as
# a NULL element, which is.na() does not see.
blob_is_null <- function(x) lengths(x) == 0

# Independent referee for the contract: HMAC-SHA256 via openssl, first `bytes`
# bytes, as lower-case hex.
ref_hmac_hex <- function(value, key, bytes = 32L) {
  full <- paste(as.character(openssl::sha256(charToRaw(enc2utf8(value)), key = key)), collapse = "")
  substr(full, 1, 2 * bytes)
}

# The package never loads the crypto extension, so the tests load it
# themselves, only when a folder with extensions was prepared (CI).
load_crypto <- function(con) {
  if (nzchar(.test_extension_dir())) {
    try(DBI::dbExecute(con, "SET allow_extension_repositories = 'allowed'"), silent = TRUE)
    try(suppressWarnings(DBI::dbGetQuery(con, paste0(
      "CREATE EXTENSION REPOSITORY IF NOT EXISTS query_farm ",
      "WITH PREFIX 'https://duckdb-extensions.query.farm'"))), silent = TRUE)
    try(DBI::dbExecute(con, "LOAD crypto FROM query_farm"), silent = TRUE)
  }
  .crypto_available(con)
}

skip_if_no_crypto <- function(con) {
  testthat::skip_if_not(load_crypto(con), "crypto extension not available")
}
