# internal: normalize key to raw bytes; keys > 64 bytes are hashed first
.key_raw <- function(key) {
  key_raw <- if (is.raw(key)) key else charToRaw(enc2utf8(as.character(key)[1]))
  if (length(key_raw) == 0) stop("`key` must be a non-empty raw vector or string")
  if (length(key_raw) > 64) {
    if (requireNamespace("openssl", quietly = TRUE)) {
      key_raw <- openssl::sha256(key_raw)
    } else if (requireNamespace("digest", quietly = TRUE)) {
      key_raw <- digest::digest(key_raw, algo = "sha256", serialize = FALSE, raw = TRUE)
    } else {
      stop("`key` longer than 64 bytes requires the `openssl` or `digest` ",
           "package (FIPS 198-1: H(K) is used as the key)")
    }
  }
  key_raw
}

#' HMAC-SHA256 pads for DuckDB SQL composition
#'
#' Computes the two 64-byte blocks `ipad = key XOR 0x36..` and
#' `opad = key XOR 0x5c..` (RFC 2104) as hex strings, ready to be embedded in
#' SQL built by [hmac_sql()] / [hmac_sql_exprs()]. The pads are computed once
#' per key in R - never per row. Keys longer than 64 bytes are reduced with
#' SHA-256 first (FIPS 198-1), via the `openssl` or `digest` package.
#'
#' @param key raw vector (recommended: 32 bytes, e.g. `openssl::rand_bytes(32)`)
#'   or a character string.
#'
#' @return A list with `ipad` and `opad`, each a 128-character hex string.
#'
#' @examples
#' \dontrun{
#' key32 <- openssl::rand_bytes(32)
#' pads  <- hmac_pads(key32)
#' }
#' @noRd
hmac_pads <- function(key) {
  key_raw <- .key_raw(key)
  key_raw <- c(key_raw, raw(64 - length(key_raw)))
  list(
    ipad = paste0(sprintf("%02x", bitwXor(as.integer(key_raw), 0x36L)), collapse = ""),
    opad = paste0(sprintf("%02x", bitwXor(as.integer(key_raw), 0x5cL)), collapse = "")
  )
}
