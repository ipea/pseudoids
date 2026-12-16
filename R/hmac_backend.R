# Backend for the HMAC-SHA256 SQL: the hand-written core-SQL construction
# ("sql", always available) or the Query.Farm `crypto` DuckDB extension
# ("crypto", ~25% faster on 100M rows, see evaluations/v0.2.0/). Both give
# byte-identical hex, so the choice never changes a hash or breaks a join.

# internal: TRUE when the crypto extension is already loaded on `con`. The
# package never installs or loads it, and never changes the connection's
# extension settings: that is the user's decision (see ?hash_format).
.crypto_available <- function(con) {
  isTRUE(DBI::dbGetQuery(con, paste(
    "SELECT loaded FROM duckdb_extensions() WHERE extension_name = 'crypto'"))$loaded[1])
}

# internal: pick the backend for `con` from option pseudoids.backend
# ("auto" default, "sql", "crypto"). "crypto" errors if not loaded; "auto"
# silently falls back to "sql".
.hmac_backend <- function(con) {
  choice <- getOption("pseudoids.backend", "auto")
  if (!choice %in% c("auto", "sql", "crypto")) {
    stop("option `pseudoids.backend` must be \"auto\", \"sql\" or \"crypto\"")
  }
  if (choice == "sql") return("sql")
  if (.crypto_available(con)) return("crypto")
  if (choice == "crypto") {
    stop("backend \"crypto\" requested but the `crypto` extension is not loaded on ",
         "this connection.\n  Load it first (see ?hash_format), or set ",
         "options(pseudoids.backend = \"sql\").")
  }
  "sql"
}

# internal: short fingerprint of the key, used only to name session variables
# so two keys on one connection cannot overwrite each other's variables under
# an already-built lazy query. A SHA-256 prefix of a 256-bit key reveals nothing.
.key_fingerprint <- function(key_raw) {
  substr(paste(as.character(openssl::sha256(key_raw)), collapse = ""), 1, 12)
}

# internal: put the key in a session variable and return the variable name, so
# the SQL text carries only getvariable('<name>'), never the key.
.crypto_key_variable <- function(con, key) {
  key_raw <- .key_raw(key)
  name <- paste0("pseudoids_key_", .key_fingerprint(key_raw))
  DBI::dbExecute(con, sprintf("SET VARIABLE %s = unhex('%s')", name,
                              paste(as.character(key_raw), collapse = "")))
  name
}

# internal: same idea for the core-SQL path. The two 64-byte pads (key XOR
# constants, so equivalent to the key) go into session variables as BLOBs;
# returns their names.
.sql_pad_variables <- function(con, key) {
  pads <- hmac_pads(key)
  fp <- .key_fingerprint(.key_raw(key))
  vars <- list(ipad = paste0("pseudoids_ipad_", fp), opad = paste0("pseudoids_opad_", fp))
  for (p in names(vars)) {
    DBI::dbExecute(con, sprintf("SET VARIABLE %s = unhex('%s')", vars[[p]], pads[[p]]))
  }
  vars
}

# internal: crypto-extension HMAC expression over a SQL fragment (VARCHAR).
# lower(to_hex(...)) matches the hex VARCHAR the core-SQL path returns.
.hmac_crypto_msg <- function(msg_sql, var) {
  sprintf("lower(to_hex(crypto_hmac('sha2-256', getvariable('%s'), %s)))", var, msg_sql)
}

# internal: core-SQL HMAC over a VARCHAR fragment, pads read from variables.
# Same construction as .hmac_sql_msg() (RFC 2104) minus the hex literals.
.hmac_sql_var_msg <- function(msg_sql, vars) {
  sprintf("sha256(getvariable('%s') || from_hex(sha256(getvariable('%s') || encode(%s))))",
          vars$opad, vars$ipad, msg_sql)
}

# internal: version of the DuckDB ENGINE (SELECT version()), not of the R
# package. Split out so tests can simulate an old engine.
.duckdb_version <- function(con) {
  DBI::dbGetQuery(con, "SELECT version() AS v")$v[1]
}

# internal: SET VARIABLE / getvariable() need DuckDB >= 1.1. Fail with a clear
# message instead of a parser error. Tolerant regex ("v1.1.0-dev"); an
# unparseable version is let through. Not cached: a connection has no stable
# identity (its address is reused after it closes), and the query is trivial.
.check_duckdb_version <- function(con) {
  v <- .duckdb_version(con)
  m <- regmatches(v, regexec("^v?([0-9]+)[.]([0-9]+)", v))[[1]]
  if (length(m) == 3) {
    major <- as.integer(m[2]); minor <- as.integer(m[3])
    if (major < 1 || (major == 1 && minor < 1)) {
      stop("pseudoids needs DuckDB >= 1.1.0 (session variables); ",
           "this connection runs ", v, ". Update the `duckdb` R package.")
    }
  }
  invisible(TRUE)
}

# internal: single entry point used by hash_columns() and hmac_check().
.hmac_expr <- function(con, key, msg_sql, backend = .hmac_backend(con)) {
  .check_duckdb_version(con)
  if (backend == "crypto") {
    .hmac_crypto_msg(msg_sql, .crypto_key_variable(con, key))
  } else {
    .hmac_sql_var_msg(msg_sql, .sql_pad_variables(con, key))
  }
}

# internal: read and validate the hash-format options. They are options and
# not function arguments on purpose: they change every hash, so they are for
# experienced users who set them once for a whole project, not per call.
#   pseudoids.bytes   whole number 10..32, default 16 (RFC 2104: half
#                            of SHA-256's 32 bytes; 10 bytes = 80 bits is the floor)
#   pseudoids.output  "blob" (default) or "hex"
.hash_settings <- function() {
  bytes <- getOption("pseudoids.bytes", 16L)
  output <- getOption("pseudoids.output", "blob")
  if (!is.numeric(bytes) || length(bytes) != 1 || is.na(bytes) ||
      bytes != round(bytes) || bytes < 10 || bytes > 32) {
    stop("option `pseudoids.bytes` must be a whole number from 10 to 32 ",
         "(under 10 bytes = 80 bits is below the RFC 2104 minimum); got: ", format(bytes))
  }
  if (!identical(output, "blob") && !identical(output, "hex")) {
    stop("option `pseudoids.output` must be \"blob\" or \"hex\"; got: ",
         format(output))
  }
  list(bytes = as.integer(bytes), output = output)
}

# internal: keep the first `bytes` bytes of a full 64-char hex HMAC expression.
# Done on the hex text (left()) because DuckDB BLOBs cannot be sliced; the
# default output is then converted back to a BLOB of exactly `bytes` bytes.
.truncate_hash <- function(hex_expr, bytes, output = "blob") {
  cut <- if (bytes < 32) sprintf("left(%s, %d)", hex_expr, as.integer(2 * bytes)) else hex_expr
  if (output == "hex") cut else sprintf("from_hex(%s)", cut)
}
