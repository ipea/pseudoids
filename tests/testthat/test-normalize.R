# Frozen vectors for the normalizers: these exact outputs are part of the hash
# contract. Changing one changes every hash, so a failure here means a major
# version, not a test to "fix".

norm_values <- function(type, values, sql_type = "VARCHAR", format = NULL) {
  con <- local_duckdb_con()
  df <- data.frame(v = values)
  DBI::dbWriteTable(con, "nv", df)
  if (sql_type != "VARCHAR" && sql_type != class_sql(values)) {
    DBI::dbExecute(con, sprintf("CREATE TABLE nv2 AS SELECT CAST(v AS %s) AS v FROM nv", sql_type))
    tbl <- "nv2"
  } else tbl <- "nv"
  expr <- .norm_sql(type, "v", sql_type, format)
  DBI::dbGetQuery(con, sprintf("SELECT %s AS out FROM %s", expr, tbl))$out
}
class_sql <- function(x) if (is.character(x)) "VARCHAR" else if (inherits(x, "Date")) "DATE" else "OTHER"

test_that("cpf: punctuation, lost zeros, junk", {
  out <- norm_values("cpf", c("123.456.789-09", "12345678909", "1234567890", "",
                              "00000000000", "11111111111", "123456789012", NA))
  expect_identical(out, c("12345678909", "12345678909", "01234567890", NA,
                          NA, NA, NA, NA))
})

test_that("cnpj: more than 14 digits is invalid, not truncated by lpad()", {
  expect_identical(norm_values("cnpj", c("123456789012345", "12345678901234", "")), c(NA, "12345678901234", NA))
})

test_that("masked cpf/cnpj (any '*') become NULL, not a padded fake id", {
  expect_identical(norm_values("cpf", c("***.123.456-**", "***123456**", "123.456.789-09")),
                   c(NA, NA, "12345678909"))
  expect_identical(norm_values("cnpj", c("**.345.678/0001-95", "12.345.678/0001-95")),
                   c(NA, "12345678000195"))
})

test_that("cpf: BIGINT and VARCHAR give the same normalized value", {
  a <- norm_values("cpf", c("01234567890", "12345678909"))
  b <- norm_values("cpf", c(1234567890, 12345678909), sql_type = "BIGINT")
  expect_identical(a, b)
})

test_that("cnpj: numeric padded, alphanumeric kept upper-case, invalid NULL", {
  out <- norm_values("cnpj", c("12.345.678/0001-95", "12.abc.345/01de-35", "345678000195",
                               "", "00000000000000", "123", "12ABC34501DE356"))
  # "123" is padded like any numeric id: leading zeros may have been lost
  expect_identical(out, c("12345678000195", "12ABC34501DE35", "00345678000195",
                          NA, NA, "00000000000123", NA))
})

test_that("name: accents, case, punctuation, spaces; only empty becomes NULL", {
  out <- norm_values("name", c("  José d'Ávila-Silva  ", "MARIA   DA  SILVA", "N/A", "Null",
                               "", "  ", "123 !!", NA, "Ação_ç/Ü"))
  expect_identical(out, c("jose davila silva", "maria da silva", "n a", "null",
                          NA, NA, NA, NA, "acao c u"))
})

test_that("date: DATE and TIMESTAMP need no format and give ISO", {
  d <- norm_values("date", as.Date(c("2024-03-05", NA)), sql_type = "DATE")
  expect_identical(d, c("2024-03-05", NA))
  ts <- norm_values("date", c("2024-03-05 14:30:00", NA), sql_type = "TIMESTAMP")
  expect_identical(ts, c("2024-03-05", NA))
})

test_that("date: text and integer dates need an explicit format, never a guess", {
  out <- norm_values("date", c("05/03/2024", "31/02/2024", "garbage", NA), format = "%d/%m/%Y")
  expect_identical(out, c("2024-03-05", NA, NA, NA))
  expect_identical(norm_values("date", c(20240305, 20241301), sql_type = "BIGINT", format = "%Y%m%d"),
                   c("2024-03-05", NA))
  expect_error(norm_values("date", "05/03/2024"), "never guesses")
  expect_error(norm_values("date", "05/03/2024", format = "%d'; DROP"), "invalid date format")
})

test_that("unsupported column type / unknown type are rejected", {
  expect_error(.norm_sql("name", "v", "BIGINT"), "not supported")
  expect_error(.norm_sql("pis", "v", "VARCHAR"), "unknown normalization type")
  expect_error(.norm_sql("nis", "v", "DATE"), "not supported")
})

test_that("hash_columns(types=): same CPF in any shape gives one hash; junk hashes to NULL", {
  con <- local_duckdb_con()
  key <- as.raw(1:32)
  DBI::dbWriteTable(con, "a", data.frame(cpf = c("123.456.789-09", "00000000000", "1234567890"),
                                         stringsAsFactors = FALSE))
  DBI::dbExecute(con, "CREATE TABLE b AS SELECT * FROM
    (VALUES (12345678909::BIGINT), (0::BIGINT), (1234567890::BIGINT)) t(cpf)")
  ha <- dplyr::collect(hash_columns(dplyr::tbl(con, "a"), cpf, key = key, types = c(cpf = "cpf")))
  hb <- dplyr::collect(hash_columns(dplyr::tbl(con, "b"), cpf, key = key, types = c(cpf = "cpf")))
  expect_identical(ha$cpf, hb$cpf)
  expect_true(blob_is_null(ha$cpf)[2])
  expect_false(blob_is_null(ha$cpf)[1])
  # without types the two storage shapes disagree - the bug this feature fixes
  raw_a <- dplyr::collect(hash_columns(dplyr::tbl(con, "a"), cpf, key = key))
  expect_false(identical(raw_a$cpf[1], hb$cpf[1]))
})

test_that("hash_columns(types=) validates its arguments", {
  con <- local_duckdb_con()
  DBI::dbWriteTable(con, "a", data.frame(cpf = "1", other = "x", stringsAsFactors = FALSE))
  t <- dplyr::tbl(con, "a")
  key <- as.raw(1:32)
  expect_error(hash_columns(t, cpf, key = key, types = c(other = "cpf")), "not being hashed")
  expect_error(hash_columns(t, cpf, key = key, types = c(cpf = "bogus")), "unknown normalization")
  expect_error(hash_columns(t, cpf, key = key, types = c(cpf = "cpf"), formats = c(cpf = "%Y")),
               "only applies")
})

test_that("normalization_report() counts values that became NULL", {
  con <- local_duckdb_con()
  DBI::dbWriteTable(con, "a", data.frame(cpf = c("12345678909", "11111111111", NA, "abc"),
                                         stringsAsFactors = FALSE))
  r <- normalization_report(dplyr::tbl(con, "a"), actions(action_hash("cpf", type = "cpf")))
  expect_equal(r$rows, 4)
  expect_equal(r$non_null_in, 3)
  expect_equal(r$became_null, 2)
})

test_that("apply_actions() reads type/format columns from the action table", {
  con <- local_duckdb_con()
  key <- as.raw(1:32)
  DBI::dbWriteTable(con, "p", data.frame(cpf = c("123.456.789-09", "00000000000"),
                                         nasc = c("05/03/2024", "01/01/2000"),
                                         stringsAsFactors = FALSE))
  acts <- data.frame(column = c("cpf", "nasc"), action = "hash",
                     type = c("cpf", "date"), format = c(NA, "%d/%m/%Y"))
  out <- dplyr::collect(apply_actions(dplyr::tbl(con, "p"), acts, key = key, shuffle = FALSE))
  expect_true(blob_is_null(out$cpf)[2])
  # same date as a real DATE column gives the same hash
  DBI::dbWriteTable(con, "q", data.frame(nasc = as.Date(c("2024-03-05", "2000-01-01"))))
  out_q <- dplyr::collect(hash_columns(dplyr::tbl(con, "q"), nasc, key = key, types = c(nasc = "date")))
  expect_identical(out$nasc, out_q$nasc)
  # type on a non-hash row, and format without date type, fail up front
  bad <- data.frame(column = "cpf", action = "remove", type = "cpf")
  expect_error(apply_actions(dplyr::tbl(con, "p"), bad), "only applies to `hash` rows")
  bad2 <- data.frame(column = "cpf", action = "hash", type = "cpf", format = "%Y")
  expect_error(apply_actions(dplyr::tbl(con, "p"), bad2, key = key), "type = date")
})

test_that("nis: digits only, zero-padded to 11, too long / empty / masked are NULL", {
  out <- norm_values("nis", c("123.45678.90-1", "12345678901", "1234567890", "", "123456789012",
                              "***.45678.90-*", NA))
  expect_identical(out, c("12345678901", "12345678901", "01234567890", NA, NA, NA, NA))
  expect_identical(norm_values("nis", c(12345678901, 1234567890), sql_type = "BIGINT"),
                   c("12345678901", "01234567890"))
})

test_that("nis: single-digit placeholders are NULL, real ids and padding unchanged", {
  out <- norm_values("nis", c("0", "00000000000", "11111111111", "123", "12345678901", "123456789012"))
  expect_identical(out, c(NA, NA, NA, "00000000123", "12345678901", NA))
})

test_that("nis: normalization_report() counts the values that became NULL", {
  con <- local_duckdb_con()
  DBI::dbWriteTable(con, "n", data.frame(nis = c("12345678901", "123456789012", "", NA)))
  r <- normalization_report(dplyr::tbl(con, "n"), actions(action_hash("nis", type = "nis")))
  expect_equal(r$non_null_in, 3)
  expect_equal(r$became_null, 2)  # "" and the 12-digit value; NA was already missing
})

test_that("nis: a different hash than the same text hashed without type (no silent join)", {
  con <- local_duckdb_con()
  DBI::dbWriteTable(con, "n", data.frame(nis = "123.45678.90-1"))
  key <- as.raw(1:32)
  a <- dplyr::collect(hash_columns(dplyr::tbl(con, "n"), nis, key = key, types = c(nis = "nis")))
  b <- dplyr::collect(hash_columns(dplyr::tbl(con, "n"), nis, key = key))
  expect_false(identical(a$nis, b$nis))
})

test_that("org_name: keeps digits, any symbol becomes a space, no suffix stripping", {
  out <- norm_values("org_name", c("PADARIA SÃO JOÃO LTDA.", "Loja 1 Ltda", "Loja 2 Ltda", "A&B COMERCIO ME",
                                   "A & B COMERCIO ME", "  ACME   S/A  ", "3M DO BRASIL", "---", "", NA))
  expect_identical(out, c("padaria sao joao ltda", "loja 1 ltda", "loja 2 ltda", "a b comercio me",
                          "a b comercio me", "acme s a", "3m do brasil", NA, NA, NA))
})

test_that("org_name: only VARCHAR; differs from name on digits", {
  expect_error(.norm_sql("org_name", "v", "BIGINT"), "not supported")
  expect_identical(norm_values("name", "Loja 1 Ltda"), "loja ltda")
})

test_that("cnpj_base: padded to 8, alphanumeric kept, placeholders and wrong lengths NULL", {
  out <- norm_values("cnpj_base", c("12.345.678", "345678", "12.abc.345", "00000000", "",
                                    "123456789", "***45678", "AAAAAAAA", "1234567", NA))
  expect_identical(out, c("12345678", "00345678", "12ABC345", "00000000", NA, NA, NA, NA, "01234567", NA))
  expect_identical(norm_values("cnpj_base", c(1234567, 12345678), sql_type = "BIGINT"),
                   c("01234567", "12345678"))
})

test_that("cei: digits only, padded to 12; not a CNPJ (never 14)", {
  out <- norm_values("cei", c("12.345.67890/12", "12345678901", "", "1234567890123",
                              "000000000000", "999999999999", "***456789012", NA))
  expect_identical(out, c("123456789012", "012345678901", NA, NA, NA, NA, NA, NA))
  # the reason for the type: cnpj would have padded this CEI to 14 characters
  expect_identical(norm_values("cnpj", "123456789012"), "00123456789012")
})

test_that("cnpj_base/cei/cpf: DOUBLE and DECIMAL input go through BIGINT", {
  expect_identical(norm_values("cnpj_base", c(1234567, 1.5), sql_type = "DOUBLE"), c("01234567", NA))
  expect_identical(norm_values("cei", c(12345678901, 2^53), sql_type = "DOUBLE"), c("012345678901", NA))
  expect_identical(norm_values("cpf", c(1234567890, NA), sql_type = "DECIMAL(18,0)"), c("01234567890", NA))
})

test_that("date: TIMESTAMPTZ is converted to UTC before the date is taken", {
  con <- local_duckdb_con()
  skip_if_no_icu(con)
  DBI::dbExecute(con, "SET TimeZone = 'America/Sao_Paulo'")
  DBI::dbExecute(con, "CREATE TABLE z AS SELECT CAST(v AS TIMESTAMPTZ) AS v FROM
    (VALUES ('2024-03-05 23:30:00-03'), ('2024-03-05 12:00:00+00'), (NULL)) t(v)")
  expect_identical(DBI::dbGetQuery(con, "DESCRIBE z")$column_type, "TIMESTAMP WITH TIME ZONE")
  out <- DBI::dbGetQuery(con, sprintf("SELECT %s AS o FROM z", .norm_sql("date", "v", "TIMESTAMP WITH TIME ZONE")))$o
  expect_identical(out, c("2024-03-06", "2024-03-05", NA))
})

test_that("item 4/7: normalization_report() covers remove_day and a format that matches nothing", {
  con <- local_duckdb_con()
  DBI::dbWriteTable(con, "r", data.frame(
    d = c("05/03/2024", "31/02/2024", "garbage", "", NA), stringsAsFactors = FALSE))
  t <- dplyr::tbl(con, "r")
  r <- normalization_report(t, actions(action_remove_day("d", format = "%d/%m/%Y")))
  expect_identical(r$type, "remove_day")
  expect_identical(as.numeric(c(r$rows, r$non_null_in, r$became_null)), c(5, 4, 3))
  # wrong format: every value present is lost
  w <- normalization_report(t, actions(action_remove_day_month("d", format = "%Y-%m")))
  expect_identical(w$type, "remove_day_month")
  expect_identical(as.numeric(c(w$non_null_in, w$became_null)), c(4, 4))
  # remove_day is an action, not a hash type
  expect_error(hash_columns(t, d, key = "k", types = c(d = "remove_day")), "unknown normalization")
})

test_that("normalization_report() covers untyped hashes, skips remove and absent columns", {
  con <- local_duckdb_con()
  t <- local_duckdb_tbl(con, data.frame(n = c(1, 1.5, NA), s = c("a", "b", "c")))
  acts <- actions(action_hash(c("n", "gone")), action_remove("s"))
  expect_error(normalization_report(t, acts), "not present in")
  r <- normalization_report(t, acts, missing_columns = "ignore")
  expect_identical(r$column, "n")
  expect_true(is.na(r$type))
  expect_identical(as.numeric(c(r$non_null_in, r$became_null)), c(2, 1))
  expect_identical(nrow(normalization_report(t, actions(action_remove("s")))), 0L)
})

test_that("ident_raiz: cuts the check digits, drops leading zeros, invalid -> NULL", {
  norm_dg <- function(values, digits, sql_type = "VARCHAR") {
    con <- local_duckdb_con()
    DBI::dbWriteTable(con, "nv", data.frame(v = values))
    tbl <- "nv"
    if (sql_type != "VARCHAR") {
      DBI::dbExecute(con, sprintf("CREATE TABLE nv2 AS SELECT CAST(v AS %s) AS v FROM nv", sql_type))
      tbl <- "nv2"
    }
    DBI::dbGetQuery(con, sprintf("SELECT %s AS out FROM %s", .norm_sql("ident_raiz", "v", sql_type, NULL, digits), tbl))$out
  }
  expect_identical(norm_dg(c("1234567890", "12345678", "123", "12", "", NA), 2),
                   c("12345678", "123456", "1", NA, NA, NA))
  expect_identical(norm_dg(c("0012345678", "001234", "1234500", "00", "***123456"), 2),
                   c("123456", "12", "12345", NA, NA))
  expect_identical(norm_dg(c("12.345.678-90", "x"), 2), c("12345678", NA))
  # integer and text codes give the same text
  expect_identical(norm_dg(c(1234567890, 987654321), 2, "BIGINT"), c("12345678", "9876543"))
  expect_identical(norm_dg(c(1234567890, 12), 2, "DOUBLE"), c("12345678", NA))
  expect_identical(norm_dg("1234567890", 3), "1234567")
})

test_that("ident_raiz needs digits; digits needs ident_raiz", {
  expect_error(.norm_sql("ident_raiz", "v", "VARCHAR"), "needs `digits`")
  expect_error(actions(action_hash("a", type = "ident_raiz")), "needs `digits`")
  expect_error(actions(action_hash("a", type = "cpf", digits = 2)), "only applies to `hash` rows with type = ident_raiz")
  expect_error(actions(action_hash("a", type = "ident_raiz", digits = 0)), "at least 1")
  expect_error(actions(action_hash("a", type = "ident_raiz", digits = 1.5)), "at least 1")
  acts <- actions(action_hash("a", type = "ident_raiz", digits = 2), action_hash("b", type = "nis"))
  expect_named(acts, c("column", "action", "type", "format", "digits"))
  expect_identical(acts$digits, c(2L, NA))
})

test_that("ident_raiz in apply_actions: the root of a 10-digit integer hashes like the 8-digit text", {
  con <- local_duckdb_con()
  DBI::dbWriteTable(con, "cad", data.frame(co_familiar_fam = c(1234567890, 987654321, 12)))
  DBI::dbWriteTable(con, "cond", data.frame(cd_familia = c("12345678", "9876543", "55")))
  key <- charToRaw("some-key")
  a <- dplyr::collect(apply_actions(dplyr::tbl(con, "cad"),
         actions(action_hash("co_familiar_fam", type = "ident_raiz", digits = 2)), key = key))
  b <- dplyr::collect(apply_actions(dplyr::tbl(con, "cond"), actions(action_hash("cd_familia")), key = key))
  expect_identical(a$co_familiar_fam[1:2], b$cd_familia[1:2])
  expect_null(a$co_familiar_fam[[3]])   # 2 digits or fewer: nothing left, so NULL
  r <- normalization_report(dplyr::tbl(con, "cad"), actions(action_hash("co_familiar_fam", type = "ident_raiz", digits = 2)))
  expect_identical(r$became_null, 1)
})
