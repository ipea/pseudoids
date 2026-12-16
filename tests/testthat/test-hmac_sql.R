test_that("hmac_sql() matches the documented SQL template", {
  pads <- hmac_pads("Jefe")
  expr <- hmac_sql("cpf", pads)
  expect_identical(
    expr,
    sprintf(
      "sha256(from_hex('%s') || from_hex(sha256(from_hex('%s') || encode(\"cpf\"))))",
      pads$opad, pads$ipad
    )
  )
})

test_that("raw = TRUE omits encode() and uses the fragment as-is", {
  pads <- hmac_pads("Jefe")
  expr <- hmac_sql("cpf", pads, raw = TRUE)
  expect_identical(
    expr,
    sprintf(
      "sha256(from_hex('%s') || from_hex(sha256(from_hex('%s') || (\"cpf\"))))",
      pads$opad, pads$ipad
    )
  )
  expect_false(grepl("encode(", expr, fixed = TRUE))
})

test_that("column names with embedded double quotes are escaped", {
  pads <- hmac_pads("Jefe")
  expr <- hmac_sql('weird"col', pads)
  expect_match(expr, '"weird""col"', fixed = TRUE)
})

test_that("hmac_sql() validates its inputs", {
  pads <- hmac_pads("Jefe")
  expect_error(hmac_sql(c("a", "b"), pads))
  expect_error(hmac_sql(NA_character_, pads))
})

test_that("hmac_sql_exprs() names and fragments are correct, with default and custom suffix", {
  pads <- hmac_pads("Jefe")
  cols <- c("cpf", "nis")
  exprs <- hmac_sql_exprs(cols, pads)
  expect_named(exprs, c("cpf_anon", "nis_anon"))
  expect_identical(exprs[["cpf_anon"]], sprintf('%s AS "cpf_anon"', hmac_sql("cpf", pads)))
  expect_identical(exprs[["nis_anon"]], sprintf('%s AS "nis_anon"', hmac_sql("nis", pads)))

  exprs2 <- hmac_sql_exprs(cols, pads, suffix = "_hash")
  expect_named(exprs2, c("cpf_hash", "nis_hash"))
})

test_that("hmac_sql_exprs() errors on empty or duplicated cols", {
  pads <- hmac_pads("Jefe")
  expect_error(hmac_sql_exprs(character(0), pads))
  expect_error(hmac_sql_exprs(c("cpf", "cpf"), pads))
  expect_error(hmac_sql_exprs(c("cpf", NA), pads))
})
