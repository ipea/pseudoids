# Backend tests: the optional `crypto` extension must give byte-identical hex
# to the core-SQL path, and must keep the key out of the rendered SQL.

test_that("backend option is validated", {
  con <- local_duckdb_con()
  withr::local_options(pseudoids.backend = "bogus")
  expect_error(.hmac_backend(con), "must be")
})

test_that("backend = 'sql' never touches the extension", {
  con <- local_duckdb_con()
  withr::local_options(pseudoids.backend = "sql")
  expect_identical(.hmac_backend(con), "sql")
})

test_that("backend = 'crypto' errors clearly when the extension is not loaded", {
  con <- local_duckdb_con()
  withr::local_options(pseudoids.backend = "crypto")
  expect_error(.hmac_backend(con), "not loaded")
})

test_that("backend = 'auto' uses SQL and leaves the connection's extensions alone", {
  con <- local_duckdb_con()
  withr::local_options(pseudoids.backend = "auto")
  state <- function() DBI::dbGetQuery(
    con, "SELECT extension_name, loaded, installed FROM duckdb_extensions() ORDER BY 1")
  before <- state()
  expect_identical(.hmac_backend(con), "sql")
  expect_identical(state(), before)
})

test_that("both backends pass the RFC 4231 vectors", {
  con <- local_duckdb_con()
  skip_if_no_crypto(con)
  expect_true(hmac_check(con, backend = "sql"))
  expect_true(hmac_check(con, backend = "crypto"))
})

test_that("hash_columns() gives identical hashes on both backends, VARCHAR and BIGINT", {
  con <- local_duckdb_con()
  skip_if_no_crypto(con)
  key <- as.raw(1:32)
  df <- data.frame(cpf = c("12345678909", NA, "98765432100"),
                   nis = c(1L, 2L, NA), stringsAsFactors = FALSE)
  t <- local_duckdb_tbl(con, df)
  run <- function(b) {
    withr::local_options(pseudoids.backend = b)
    dplyr::collect(hash_columns(t, c(cpf, nis), key = key))
  }
  expect_identical(run("crypto"), run("sql"))
})

test_that("crypto backend keeps the key out of the rendered SQL", {
  con <- local_duckdb_con()
  skip_if_no_crypto(con)
  key <- as.raw(1:32)
  withr::local_options(pseudoids.backend = "crypto")
  t <- local_duckdb_tbl(con, data.frame(cpf = "1", stringsAsFactors = FALSE))
  sql <- as.character(dbplyr::sql_render(hash_columns(t, cpf, key = key)))
  expect_false(grepl(paste(as.character(key), collapse = ""), sql, fixed = TRUE))
  expect_match(sql, "getvariable")
})

test_that("two keys on one connection do not clobber each other", {
  con <- local_duckdb_con()
  skip_if_no_crypto(con)
  withr::local_options(pseudoids.backend = "crypto")
  t <- local_duckdb_tbl(con, data.frame(cpf = "1", stringsAsFactors = FALSE))
  a <- hash_columns(t, cpf, key = as.raw(1:32))
  b <- hash_columns(t, cpf, key = as.raw(33:64))   # built after `a`
  expect_false(identical(dplyr::collect(a)$cpf, dplyr::collect(b)$cpf))
  withr::local_options(pseudoids.backend = "sql")
  expect_identical(dplyr::collect(a)$cpf,
                   dplyr::collect(hash_columns(t, cpf, key = as.raw(1:32)))$cpf)
})

# Exit criterion of the key-out-of-SQL step: nothing a pipeline might persist
# (rendered SQL, a serialized lazy tbl as `targets` stores it, an error message
# that echoes the query) may contain the key or the pads derived from it.
test_that("no key or pad hex leaks into SQL, serialized tbl or error messages", {
  key <- as.raw(1:32)
  pads <- hmac_pads(key)
  secrets <- c(paste(as.character(key), collapse = ""), pads$ipad, pads$opad)
  has_secret <- function(x) {
    txt <- if (is.raw(x)) rawToChar(x[x != as.raw(0)]) else x
    # useBytes: a serialized object is binary, not valid text in any locale
    any(vapply(secrets, grepl, logical(1), x = txt, fixed = TRUE, useBytes = TRUE))
  }

  for (backend in c("sql", "crypto")) {
    con <- local_duckdb_con()
    if (backend == "crypto") skip_if_no_crypto(con)
    withr::local_options(pseudoids.backend = backend)
    t <- local_duckdb_tbl(con, data.frame(cpf = "1", stringsAsFactors = FALSE))
    h <- hash_columns(t, cpf, key = key)

    expect_false(has_secret(as.character(dbplyr::sql_render(h))), info = backend)
    expect_false(has_secret(serialize(h, NULL)), info = backend)

    # DuckDB echoes the failing query in its error; drop the table to force one
    DBI::dbExecute(con, "DROP TABLE t")
    msg <- tryCatch(dplyr::collect(h), error = conditionMessage)
    expect_type(msg, "character")
    expect_false(has_secret(msg), info = backend)
  }
})

test_that("an engine older than DuckDB 1.1 fails clearly, on every call", {
  con <- local_duckdb_con()
  testthat::local_mocked_bindings(.duckdb_version = function(con) "v1.1.0-dev123")
  expect_silent(.check_duckdb_version(con))
  # an earlier passing check must not hide an old engine
  testthat::local_mocked_bindings(.duckdb_version = function(con) "v1.0.0")
  expect_error(.check_duckdb_version(con), "DuckDB >= 1.1.0")
  testthat::local_mocked_bindings(.duckdb_version = function(con) "garbage")
  expect_silent(.check_duckdb_version(con))
})
