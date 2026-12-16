# FROZEN HASH CONTRACT v1
#
# Every literal below is part of the contract: with key = bytes 1..32, these
# inputs must always produce these exact hashes. The expected values were
# computed outside the package with openssl::sha256(x, key = key) (full
# 32-byte HMAC-SHA256, lower-case hex); the default contract keeps the first
# 16 bytes as a BLOB (32 hex characters).
#
# A failure here is NOT a test to "fix": it means a hash changed, which breaks
# every join made with older data. Changing any value requires a major version
# bump and a note in NEWS.md.

contract_key <- as.raw(1:32)

# The canonical input behind each expected hash below (same names). The tests
# use these and add their own spelling variants inline.
contract_input <- list(
  cpf             = "12345678909",
  cpf_pad         = "01234567890",
  cnpj_num        = "12345678000195",
  cnpj_alnum      = "12ABC34501DE35",
  name            = "jose davila silva",
  date            = "2024-03-05",
  raw_text        = "Maria Silva",
  raw_int_as_text = 42
)

contract_full <- c(
  cpf             = "cd3f1bb9b3b79334e06cc197c08594e82516470e9978439813948b29ccca81b5",
  cpf_pad         = "b14eedf08611b7a578797d652c9b5536c3b32dcb6968d51b5d12d8cc47705e0e",
  cnpj_num        = "ffad70f53e01a9efc7ed6da828c4179ef073430201e5f1fa0f1c64d104aef602",
  cnpj_alnum      = "9fdf79dd8d34190346f4cf327f3f1dbebbf3b38f4dfeb5949a3f875d5cabb7a6",
  name            = "2088e4ba060598b0a59824a6edbe2feaf80c98810638f530e57d6a797b950c70",
  date            = "01ef0786d468fdf9124c869794a3a09c7502cbd2308bee6b0b5070d0618787cb",
  raw_text        = "b6e22a4e50f2ebcd19c0989ff5c0310e9998b1f15a627bd287c80370f4f9cbec",
  raw_int_as_text = "0d13d6d62b744d943b45268df23fd581a4d3ae16d3016ac1306991f5be78e996"
)

# Hash a one-column table and return the first value as hex (NA for NULL).
contract_hash <- function(con, values, sql_type = "VARCHAR", type = NULL, format = NULL,
                          bytes = 32, output = "hex") {
  withr::local_options(pseudoids.bytes = bytes, pseudoids.output = output,
                       .local_envir = parent.frame())
  DBI::dbExecute(con, "DROP TABLE IF EXISTS cv")
  DBI::dbWriteTable(con, "cv", data.frame(v = values, stringsAsFactors = FALSE))
  if (sql_type != "VARCHAR") {
    DBI::dbExecute(con, sprintf("CREATE OR REPLACE TABLE cv AS SELECT CAST(v AS %s) AS v FROM cv", sql_type))
  }
  tt <- if (is.null(type)) NULL else c(v = type)
  ff <- if (is.null(format)) NULL else c(v = format)
  dplyr::collect(hash_columns(dplyr::tbl(con, "cv"), v, key = contract_key,
                              types = tt, formats = ff))$v
}

test_that("contract: default settings are 16 bytes, BLOB", {
  expect_identical(.hash_settings(), list(bytes = 16L, output = "blob"))
})

test_that("contract: untyped columns hash the text as stored", {
  con <- local_duckdb_con()
  expect_identical(contract_hash(con, contract_input$raw_text), unname(contract_full["raw_text"]))
  # an integer column is hashed as its decimal text
  expect_identical(contract_hash(con, contract_input$raw_int_as_text, sql_type = "BIGINT"), unname(contract_full["raw_int_as_text"]))
  # no normalization without a type: formatting changes the hash
  expect_false(identical(contract_hash(con, "123.456.789-09"), unname(contract_full["cpf"])))
})

test_that("contract: every spelling of a CPF hashes to the same value", {
  con <- local_duckdb_con()
  for (v in c(contract_input$cpf, "123.456.789-09", " 123 456 789 09 ")) {
    expect_identical(contract_hash(con, v, type = "cpf"), unname(contract_full["cpf"]), info = v)
  }
  expect_identical(contract_hash(con, 12345678909, sql_type = "BIGINT", type = "cpf"),
                   unname(contract_full["cpf"]))
  # lost leading zero is restored
  for (v in c(contract_input$cpf_pad, "1234567890")) {
    expect_identical(contract_hash(con, v, type = "cpf"), unname(contract_full["cpf_pad"]), info = v)
  }
  expect_identical(contract_hash(con, 1234567890, sql_type = "BIGINT", type = "cpf"),
                   unname(contract_full["cpf_pad"]))
})

test_that("contract: invalid CPF/CNPJ/name/date hash to NULL, never to a shared value", {
  con <- local_duckdb_con()
  for (v in c("", "00000000000", "11111111111", "123456789012", "***.123.456-**")) {
    expect_true(is.na(contract_hash(con, v, type = "cpf")), info = v)
  }
  for (v in c("", "00000000000000", "12ABC34501DE356", "**.345.678/0001-95")) {
    expect_true(is.na(contract_hash(con, v, type = "cnpj")), info = v)
  }
  for (v in c("", "   ", "123 !!")) {
    expect_true(is.na(contract_hash(con, v, type = "name")), info = v)
  }
  for (v in c("garbage", "31/02/2024")) {
    expect_true(is.na(contract_hash(con, v, type = "date", format = "%d/%m/%Y")), info = v)
  }
})

test_that("contract: CNPJ numeric and alphanumeric", {
  con <- local_duckdb_con()
  for (v in c(contract_input$cnpj_num, "12.345.678/0001-95")) {
    expect_identical(contract_hash(con, v, type = "cnpj"), unname(contract_full["cnpj_num"]), info = v)
  }
  for (v in c(contract_input$cnpj_alnum, "12.abc.345/01de-35")) {
    expect_identical(contract_hash(con, v, type = "cnpj"), unname(contract_full["cnpj_alnum"]), info = v)
  }
})

test_that("contract: names are lower-case, unaccented, punctuation-free", {
  con <- local_duckdb_con()
  for (v in c(contract_input$name, "  José d'Ávila-Silva  ", "JOSE   DAVILA SILVA")) {
    expect_identical(contract_hash(con, v, type = "name"), unname(contract_full["name"]), info = v)
  }
})

test_that("contract: dates are ISO, whatever the storage and format", {
  con <- local_duckdb_con()
  target <- unname(contract_full["date"])
  expect_identical(contract_hash(con, contract_input$date, sql_type = "DATE", type = "date"), target)
  expect_identical(contract_hash(con, "2024-03-05 14:30:00", sql_type = "TIMESTAMP", type = "date"), target)
  expect_identical(contract_hash(con, "05/03/2024", type = "date", format = "%d/%m/%Y"), target)
  expect_identical(contract_hash(con, "2024-03-05", type = "date", format = "%Y-%m-%d"), target)
  expect_identical(contract_hash(con, 20240305, sql_type = "BIGINT", type = "date", format = "%Y%m%d"), target)
})

test_that("contract: truncation keeps the first bytes of the full HMAC; BLOB = hex decoded", {
  con <- local_duckdb_con()
  for (b in c(10, 12, 14, 16, 20, 32)) {
    hex <- contract_hash(con, contract_input$cpf, type = "cpf", bytes = b, output = "hex")
    expect_identical(hex, substr(contract_full[["cpf"]], 1, 2 * b), info = b)
    blob <- contract_hash(con, contract_input$cpf, type = "cpf", bytes = b, output = "blob")
    expect_identical(paste(as.character(blob[[1]]), collapse = ""), hex, info = b)
  }
})

test_that("contract: both backends give the identical contract values", {
  con <- local_duckdb_con()
  skip_if_no_crypto(con)
  for (backend in c("sql", "crypto")) {
    withr::local_options(pseudoids.backend = backend)
    expect_identical(contract_hash(con, "12.345.678/0001-95", type = "cnpj"),
                     unname(contract_full["cnpj_num"]), info = backend)
  }
})

test_that("contract: RFC 4231 vectors hold on both backends", {
  con <- local_duckdb_con()
  expect_true(hmac_check(con, backend = "sql"))
  if (load_crypto(con)) expect_true(hmac_check(con, backend = "crypto"))
})

# Added in 0.4.0 (new type, opt-in): the vectors above are untouched.
contract_input$nis <- "12345678901"
contract_full["nis"] <- "d116d1c6b99fa99ed003f49555e30cc26d7d67cec10d57755bfe7dd9a1a43605"

test_that("contract: NIS is digits only, zero-padded to 11", {
  con <- local_duckdb_con()
  for (v in c(contract_input$nis, "123.45678.90-1")) {
    expect_identical(contract_hash(con, v, type = "nis"), unname(contract_full["nis"]), info = v)
  }
  expect_identical(contract_hash(con, 12345678901, sql_type = "BIGINT", type = "nis"),
                   unname(contract_full["nis"]))
  for (v in c("", "123456789012", "***.45678.90-*")) {
    expect_true(is.na(contract_hash(con, v, type = "nis")), info = v)
  }
})

# Added in 0.4.0 (org_name): new entry, vectors above untouched.
contract_input$org_name <- "loja 1 ltda"
contract_full["org_name"] <- "e40e193c861e07794c3c42509726778bcda141ee417b53d9e61318a4b529b5b9"

test_that("contract: org_name keeps digits and spaces out punctuation", {
  con <- local_duckdb_con()
  for (v in c(contract_input$org_name, "LOJA 1 LTDA.", "Loja  1-Ltda")) {
    expect_identical(contract_hash(con, v, type = "org_name"), unname(contract_full["org_name"]), info = v)
  }
  expect_false(identical(contract_hash(con, "Loja 2 Ltda", type = "org_name"), unname(contract_full["org_name"])))
  expect_true(is.na(contract_hash(con, "---", type = "org_name")))
})

# Added in 0.5.0 (cnpj_base, cei): new entries, vectors above untouched. The
# expected values come from openssl::sha256(x, key = 1:32), outside the package.
contract_input$cnpj_base <- "01234567"
contract_full["cnpj_base"] <- "6d4328c1603ecec8df3af1b4c512fa685e817468fb400a7ba23ddb22edca3d42"
contract_input$cnpj_base_alnum <- "12ABC345"
contract_full["cnpj_base_alnum"] <- "83ca1cc9bb0493310b5acb2d8d04101345d61b5b0fdd5e70fa21e4f6c9481427"
contract_input$cei <- "012345678901"
contract_full["cei"] <- "cc99d07b18d1d2ccd5b791cc577129484a30498ffaafd9aaa549f67356e7bed7"

test_that("contract: cnpj_base is 8 characters, zero-padded, alphanumeric upper-case", {
  con <- local_duckdb_con()
  for (v in c("01234567", "1.234.567", "1234567")) {
    expect_identical(contract_hash(con, v, type = "cnpj_base"), unname(contract_full["cnpj_base"]), info = v)
  }
  expect_identical(contract_hash(con, 1234567, sql_type = "BIGINT", type = "cnpj_base"),
                   unname(contract_full["cnpj_base"]))
  expect_identical(contract_hash(con, 1234567, sql_type = "DOUBLE", type = "cnpj_base"),
                   unname(contract_full["cnpj_base"]))
  for (v in c("12ABC345", "12.abc.345")) {
    expect_identical(contract_hash(con, v, type = "cnpj_base"), unname(contract_full["cnpj_base_alnum"]), info = v)
  }
  for (v in c("11111111", "", "123456789")) {
    expect_true(is.na(contract_hash(con, v, type = "cnpj_base")), info = v)
  }
  # 00000000 is a real root (Banco do Brasil), also when its zeros were lost
  zero <- contract_hash(con, "00.000.000", type = "cnpj_base")
  expect_false(is.na(zero))
  expect_identical(contract_hash(con, 0, sql_type = "BIGINT", type = "cnpj_base"), zero)
})

test_that("contract: cei is 12 digits, zero-padded", {
  con <- local_duckdb_con()
  for (v in c("012345678901", "12345678901", "01.234.56789/01")) {
    expect_identical(contract_hash(con, v, type = "cei"), unname(contract_full["cei"]), info = v)
  }
  for (v in c("", "000000000000", "1234567890123")) {
    expect_true(is.na(contract_hash(con, v, type = "cei")), info = v)
  }
})
