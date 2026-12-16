test_that("hmac_check() validates the real RFC 4231 vectors on this DuckDB build", {
  con <- local_duckdb_con()
  expect_true(hmac_check(con))
})

test_that("hmac_check() cross-checks a user key against openssl::sha256()", {
  con <- local_duckdb_con()
  skip_if_not_installed("openssl")
  key <- charToRaw("some-secret-key")
  expect_true(hmac_check(con, key))
})

test_that("hmac_check() errors loudly on a mismatch between DuckDB and the expected vector", {
  con <- local_duckdb_con()
  # the mock replaces the core-SQL (variable) builder, so pin that backend
  withr::local_options(pseudoids.backend = "sql")
  testthat::local_mocked_bindings(
    .hmac_sql_var_msg = function(...) "'not-a-real-hmac-expression'",
    .package = "pseudoids"
  )
  expect_error(hmac_check(con), "FAILED")
})
