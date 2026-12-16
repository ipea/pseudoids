test_that("hashing is deterministic and key-sensitive; NULL passes through", {
  con <- local_duckdb_con()
  t <- local_duckdb_tbl(con, pessoa_df())
  collect_cpf <- function(key) dplyr::collect(hash_columns(t, cpf, key = key))$cpf

  h1 <- collect_cpf(charToRaw("key-one"))
  expect_identical(h1, collect_cpf(charToRaw("key-one")))
  expect_false(identical(h1[[1]], collect_cpf(charToRaw("key-two"))[[1]]))
  expect_true(blob_is_null(h1)[4])           # NA cpf in the fixture
  expect_false(any(blob_is_null(h1)[1:3]))
})

test_that("default output is a 16-byte BLOB equal to the first 16 bytes of the real HMAC", {
  con <- local_duckdb_con()
  key <- charToRaw("some-key")
  t <- local_duckdb_tbl(con, pessoa_df())
  h <- dplyr::collect(hash_columns(t, cpf, key = key))$cpf
  expect_true(all(lengths(h)[1:3] == 16))
  expect_identical(paste(as.character(h[[1]]), collapse = ""),
                   ref_hmac_hex("12345678909", key, bytes = 16))
})

test_that("the bytes/output options control size and type; hex is the BLOB's text", {
  con <- local_duckdb_con()
  key <- charToRaw("some-key")
  t <- local_duckdb_tbl(con, pessoa_df())
  for (b in c(10L, 14L, 16L, 32L)) {
    withr::local_options(pseudoids.bytes = b, pseudoids.output = "blob")
    blob <- dplyr::collect(hash_columns(t, cpf, key = key))$cpf
    withr::local_options(pseudoids.output = "hex")
    hex <- dplyr::collect(hash_columns(t, cpf, key = key))$cpf
    expect_identical(lengths(blob)[1], b)
    expect_identical(nchar(hex[1]), 2L * b)
    expect_identical(hex[1], ref_hmac_hex("12345678909", key, bytes = b))
    expect_identical(paste(as.character(blob[[1]]), collapse = ""), hex[1])
  }
})

test_that("invalid bytes/output options are rejected", {
  con <- local_duckdb_con()
  t <- local_duckdb_tbl(con, pessoa_df())
  for (bad in list(9, 33, 12.5, NA, c(10, 12))) {
    withr::local_options(pseudoids.bytes = bad)
    expect_error(hash_columns(t, cpf, key = "k"), "pseudoids.bytes")
  }
  withr::local_options(pseudoids.bytes = 16, pseudoids.output = "base64")
  expect_error(hash_columns(t, cpf, key = "k"), "pseudoids.output")
})

test_that("hash_columns() no longer accepts bytes/output as arguments", {
  con <- local_duckdb_con()
  t <- local_duckdb_tbl(con, pessoa_df())
  expect_error(hash_columns(t, cpf, key = "k", bytes = 12))
  expect_error(hash_columns(t, cpf, key = "k", output = "hex"))
})

test_that("integer column hash equals hashing the same value cast to character", {
  con <- local_duckdb_con()
  key <- charToRaw("some-key")
  df <- pessoa_df()
  t_int <- local_duckdb_tbl(con, df, "t_int")
  df_chr <- df
  df_chr$id <- as.character(df_chr$id)
  t_chr <- local_duckdb_tbl(con, df_chr, "t_chr")
  expect_identical(dplyr::collect(hash_columns(t_int, id, key = key))$id,
                   dplyr::collect(hash_columns(t_chr, id, key = key))$id)
})

test_that("matches the independent openssl HMAC on every value", {
  con <- local_duckdb_con()
  key <- charToRaw("some-key")
  df <- pessoa_df()
  t <- local_duckdb_tbl(con, df)
  withr::local_options(pseudoids.bytes = 32, pseudoids.output = "hex")
  h <- dplyr::collect(hash_columns(t, c(cpf, nome_mae), key = key))
  for (i in 1:3) expect_identical(h$cpf[i], ref_hmac_hex(df$cpf[i], key))
  expect_identical(h$nome_mae[1], ref_hmac_hex("Maria Silva", key))
})

test_that("unsupported column type errors naming the column/type", {
  con <- local_duckdb_con()
  t <- local_duckdb_tbl(con, data.frame(x = as.Date("2020-01-01")))
  expect_error(hash_columns(t, x, key = "k"), "unsupported column type")
  t2 <- local_duckdb_tbl(con, pessoa_df(), "t2")
  expect_error(hash_columns(t2, data_nascimento, key = "k"), "data_nascimento")
})

test_that("tidyselect forms all resolve to the same columns", {
  con <- local_duckdb_con()
  key <- charToRaw("some-key")
  t <- local_duckdb_tbl(con, pessoa_df())
  run <- function(sel) dplyr::collect(dplyr::arrange(hash_columns(t, {{ sel }}, key = key), id))
  h1 <- run(c(cpf, nome_mae))
  h2 <- run(starts_with("cpf") | starts_with("nome"))
  h3 <- run(where(is.character))
  expect_identical(h1$cpf, h2$cpf)
  expect_identical(h1$nome_mae, h2$nome_mae)
  expect_identical(h1$cpf, h3$cpf)
  expect_identical(h1$nome_mae, h3$nome_mae)
})

test_that("cols matching nothing errors", {
  con <- local_duckdb_con()
  t <- local_duckdb_tbl(con, pessoa_df())
  expect_error(hash_columns(t, starts_with("zzz"), key = "k"), "matched no columns")
})

test_that("a local data.frame is rejected with instructions to use DuckDB", {
  expect_error(hash_columns(pessoa_df(), cpf, key = "k"), "lazy DuckDB table")
})

test_that("DBI-connection + name= calling style matches the tbl() style", {
  con <- local_duckdb_con()
  key <- charToRaw("some-key")
  DBI::dbWriteTable(con, "pessoa", pessoa_df(), overwrite = TRUE)
  h_by_name <- hash_columns(con, cpf, key = key, name = "pessoa") |> dplyr::collect()
  h_by_tbl <- hash_columns(dplyr::tbl(con, "pessoa"), cpf, key = key) |> dplyr::collect()
  expect_identical(h_by_name$cpf, h_by_tbl$cpf)
})

test_that("hash_columns(x, name) without name on a DBI connection errors", {
  con <- local_duckdb_con()
  expect_error(hash_columns(con, cpf, key = "k"), "name")
})

test_that("item 3: whole-number DOUBLE/FLOAT/DECIMAL hash like the BIGINT, fractional is NULL", {
  con <- local_duckdb_con()
  withr::local_options(pseudoids.output = "hex", pseudoids.bytes = 32)
  key <- as.raw(1:32)
  DBI::dbExecute(con, "CREATE TABLE f AS SELECT
    CAST(v AS DOUBLE) AS d, CAST(v AS FLOAT) AS f, CAST(v AS DECIMAL(18,3)) AS c, CAST(v AS BIGINT) AS b
    FROM (VALUES (123.0), (45678901234.0), (NULL)) t(v)")
  h <- dplyr::collect(hash_columns(dplyr::tbl(con, "f"), c(d, c, b), key = key))
  expect_identical(h$d, h$b)
  expect_identical(h$c, h$b)
  expect_true(is.na(h$d[3]))
  hf <- dplyr::collect(hash_columns(dplyr::tbl(con, "f"), f, key = key))
  expect_identical(hf$f[1], h$b[1])
  # the old workaround (text) would have been "123.0": confirm we are not that
  expect_identical(h$d[1], ref_hmac_hex("123", key))
  DBI::dbExecute(con, "CREATE TABLE g AS SELECT CAST(v AS DOUBLE) AS d FROM
    (VALUES ('1.5'), ('9007199254740992'), ('9007199254740991'), ('NaN'), ('Infinity'), ('-7')) t(v)")
  r <- dplyr::collect(hash_columns(dplyr::tbl(con, "g"), d, key = key))
  expect_identical(is.na(r$d), c(TRUE, TRUE, FALSE, TRUE, TRUE, FALSE))
})

test_that("item 3: DOUBLE with type = cpf pads like the integer and counts invalid in the report", {
  con <- local_duckdb_con()
  withr::local_options(pseudoids.output = "hex", pseudoids.bytes = 32)
  DBI::dbExecute(con, "CREATE TABLE f AS SELECT CAST(v AS DOUBLE) AS d FROM
    (VALUES ('1234567890'), ('12345678909'), ('1.5'), (NULL)) t(v)")
  t <- dplyr::tbl(con, "f")
  key <- as.raw(1:32)
  a <- dplyr::collect(hash_columns(t, d, key = key, types = c(d = "cpf")))
  DBI::dbExecute(con, "CREATE TABLE i AS SELECT CAST(d AS BIGINT) AS d FROM f WHERE d = floor(d)")
  b <- dplyr::collect(hash_columns(dplyr::tbl(con, "i"), d, key = key, types = c(d = "cpf")))
  expect_identical(a$d[1:2], b$d)
  expect_true(is.na(a$d[3]))
  r <- normalization_report(t, actions(action_hash("d", type = "cpf")))
  expect_identical(as.numeric(c(r$non_null_in, r$became_null)), c(3, 1))
  expect_error(normalization_report(t, actions(action_hash("d", type = "name"))), "not supported")
})

test_that("item 11: accented / spaced column names work plain and with types", {
  con <- local_duckdb_con()
  df <- data.frame(check.names = FALSE, `NIS FAVORECIDO` = "123.45678.90-1",
                   `Data Nascimento` = "05/03/2024", `Nome Mãe` = "José d'Ávila", stringsAsFactors = FALSE)
  t <- local_duckdb_tbl(con, df)
  key <- as.raw(1:32)
  h <- dplyr::collect(hash_columns(t, c(`NIS FAVORECIDO`, `Data Nascimento`, `Nome Mãe`), key = key,
    types = c(`NIS FAVORECIDO` = "nis", `Data Nascimento` = "date", `Nome Mãe` = "name"),
    formats = c(`Data Nascimento` = "%d/%m/%Y")))
  expect_false(any(blob_is_null(h$`NIS FAVORECIDO`), blob_is_null(h$`Data Nascimento`), blob_is_null(h$`Nome Mãe`)))
})
