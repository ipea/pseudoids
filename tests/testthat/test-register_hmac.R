test_that("register_hmac() creates a macro whose output matches hash_columns() on the same value/key", {
  con <- local_duckdb_con()
  key <- charToRaw("some-secret-key")

  name <- register_hmac(con, key)
  expect_identical(name, "anon_hmac")

  probe <- "12345678909"
  from_macro <- DBI::dbGetQuery(con, sprintf("SELECT anon_hmac('%s') AS v", probe))$v

  DBI::dbWriteTable(con, "probe", data.frame(cpf = probe, stringsAsFactors = FALSE))
  withr::local_options(pseudoids.bytes = 32, pseudoids.output = "hex")
  hashed <- dplyr::collect(hash_columns(dplyr::tbl(con, "probe"), cpf, key = key))
  expect_identical(from_macro, hashed$cpf)
})

test_that("register_hmac() supports a custom macro name", {
  con <- local_duckdb_con()
  key <- charToRaw("some-secret-key")

  name <- register_hmac(con, key, name = "my_hmac")
  expect_identical(name, "my_hmac")

  probe <- "12345678909"
  from_macro <- DBI::dbGetQuery(con, sprintf("SELECT my_hmac('%s') AS v", probe))$v
  DBI::dbWriteTable(con, "probe", data.frame(cpf = probe, stringsAsFactors = FALSE))
  withr::local_options(pseudoids.bytes = 32, pseudoids.output = "hex")
  hashed <- dplyr::collect(hash_columns(dplyr::tbl(con, "probe"), cpf, key = key))
  expect_identical(from_macro, hashed$cpf)
})

test_that("validate = FALSE skips the RFC 4231 check", {
  con <- local_duckdb_con()
  key <- charToRaw("some-secret-key")

  called <- FALSE
  testthat::local_mocked_bindings(
    hmac_check = function(...) {
      called <<- TRUE
      invisible(TRUE)
    }
  )
  register_hmac(con, key, validate = FALSE)
  expect_false(called)
})
