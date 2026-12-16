# Installs in TEST_DUCKDB_EXTENSIONS the DuckDB extensions the tests need. Used
# in CI, and locally to run the ICU tests.
dir <- Sys.getenv("TEST_DUCKDB_EXTENSIONS")
stopifnot(nzchar(dir))
con <- DBI::dbConnect(duckdb::duckdb())
DBI::dbExecute(con, sprintf("SET extension_directory = '%s'", dir))
DBI::dbExecute(con, "INSTALL icu")

# third-party and optional: never fail the job because of it
try({
  DBI::dbExecute(con, "SET allow_extension_repositories = 'allowed'")
  suppressWarnings(DBI::dbGetQuery(con, paste0(
    "CREATE EXTENSION REPOSITORY IF NOT EXISTS query_farm ",
    "WITH PREFIX 'https://duckdb-extensions.query.farm'")))
  DBI::dbExecute(con, "INSTALL crypto FROM query_farm")
})
DBI::dbDisconnect(con, shutdown = TRUE)
