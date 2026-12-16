# Shared fixtures for tests that need a live DuckDB connection or a
# lazy `tbl` built from a local data.frame. Centralized here so individual
# test files don't repeat the connect/copy/defer boilerplate.

local_duckdb_con <- function(env = parent.frame()) {
  testthat::skip_if_not_installed("duckdb")
  # Tests must not download anything or write in the user's home: extensions
  # are never installed on their own, and the home is temporary when the driver
  # supports it (shared_home, recent duckdb).
  # at most two threads, the CRAN limit
  args <- list(config = list(autoinstall_known_extensions = "false", threads = "2"))
  if ("shared_home" %in% names(formals(duckdb::duckdb))) args$shared_home <- FALSE
  con <- DBI::dbConnect(do.call(duckdb::duckdb, args))
  ext <- .test_extension_dir()
  if (nzchar(ext)) DBI::dbExecute(con, sprintf("SET extension_directory = '%s'", ext))
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE), envir = env)
  con
}

# Folder with the DuckDB extensions installed for the tests (set in CI). When
# it is set a missing ICU is a failure, so those tests cannot be skipped forever.
.test_extension_dir <- function() Sys.getenv("TEST_DUCKDB_EXTENSIONS", "")

skip_if_no_icu <- function(con) {
  if (nzchar(.test_extension_dir())) {
    DBI::dbExecute(con, "LOAD icu")
  } else {
    ok <- tryCatch({ DBI::dbExecute(con, "LOAD icu"); TRUE }, error = function(e) FALSE)
    testthat::skip_if_not(ok, "DuckDB ICU extension not installed")
  }
}

local_duckdb_tbl <- function(con, df, name = "t") {
  DBI::dbWriteTable(con, name, df, overwrite = TRUE)
  dplyr::tbl(con, name)
}

# A small fixture reused across hash_columns()/strip_day()/apply_actions()
# tests, so the same values get exercised on both the local and DuckDB
# lazy paths.
pessoa_df <- function() {
  data.frame(
    id = c(1L, 2L, 3L, 4L),
    cpf = c("12345678909", "98765432100", "11111111111", NA_character_),
    nome_mae = c("Maria Silva", "Joana Souza", "Ana Lima", "Rita Alves"),
    data_nascimento = as.Date(c("1987-12-05", "1990-01-15", "2000-06-30", NA)),
    stringsAsFactors = FALSE
  )
}
