strip_values <- function(values, sql_type = "VARCHAR", format = NULL) {
  con <- local_duckdb_con()
  DBI::dbWriteTable(con, "sd", data.frame(d = values, stringsAsFactors = FALSE))
  if (sql_type != "VARCHAR") {
    DBI::dbExecute(con, sprintf("CREATE TABLE sd2 AS SELECT CAST(d AS %s) AS d FROM sd", sql_type))
    tbl <- dplyr::tbl(con, "sd2")
  } else tbl <- dplyr::tbl(con, "sd")
  fm <- if (is.null(format)) NULL else c(d = format)
  dplyr::collect(strip_day(tbl, d, formats = fm))$d
}

test_that("DATE and TIMESTAMP columns reduce to YYYY-MM with no format", {
  expect_identical(strip_values(c("1987-12-05", "1990-01-15"), "DATE"), c("1987-12", "1990-01"))
  expect_identical(strip_values("1987-12-05 10:30:00", "TIMESTAMP"), "1987-12")
})

test_that("text dates need a format; each common format parses", {
  cases <- list("%Y-%m-%d" = "1987-12-05", "%d/%m/%Y" = "05/12/1987", "%d-%m-%Y" = "05-12-1987",
                "%Y/%m/%d" = "1987/12/05", "%Y%m%d" = "19871205")
  for (fmt in names(cases)) {
    expect_identical(strip_values(cases[[fmt]], format = fmt), "1987-12", info = fmt)
  }
})

test_that("the format decides day/month: 05/03/2024 is March or May as told", {
  expect_identical(strip_values("05/03/2024", format = "%d/%m/%Y"), "2024-03")
  expect_identical(strip_values("05/03/2024", format = "%m/%d/%Y"), "2024-05")
})

test_that("integer dates work with a format", {
  expect_identical(strip_values(19871205, sql_type = "BIGINT", format = "%Y%m%d"), "1987-12")
})

test_that("a text date without a format is an error, never a guess", {
  expect_error(strip_values("05/12/1987"), "never guesses")
})

test_that("unparseable, blank and missing values become NULL", {
  out <- strip_values(c("1987-12-05", "not-a-date", "", NA), format = "%Y-%m-%d")
  expect_identical(out, c("1987-12", NA, NA, NA))
})

test_that("unsupported column type and bad arguments error", {
  con <- local_duckdb_con()
  t <- local_duckdb_tbl(con, data.frame(x = c(1.5, 2.5)))
  expect_error(strip_day(t, x), "not supported as a date")
  expect_error(strip_day(t, starts_with("zzz")), "matched no columns")
  expect_error(strip_day(data.frame(d = "2020-01-01"), d), "lazy DuckDB table")
  t2 <- local_duckdb_tbl(con, data.frame(d = "2020-01-01", stringsAsFactors = FALSE), "t2")
  expect_error(strip_day(t2, d, formats = c(zzz = "%Y")), "among the selected columns")
})

test_that("item 8: remove_day needs a day; a year-month text becomes NULL, silently", {
  # misuse: '2024-03' has no day, so '%Y-%m-%d' does not parse it
  expect_identical(strip_values(c("2024-03", "2024-03-05"), format = "%Y-%m-%d"), c(NA, "2024-03"))
})

test_that("item 6: TIMESTAMPTZ works in remove_day, in UTC whatever the session zone", {
  con <- local_duckdb_con()
  skip_if_no_icu(con)
  DBI::dbExecute(con, "SET TimeZone = 'America/Sao_Paulo'")
  DBI::dbExecute(con, "CREATE TABLE z AS SELECT CAST(v AS TIMESTAMPTZ) AS d FROM
    (VALUES ('2024-03-31 23:30:00-03'), (NULL)) t(v)")
  expect_identical(dplyr::collect(strip_day(dplyr::tbl(con, "z"), d))$d, c("2024-04", NA))
})
