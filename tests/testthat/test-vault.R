test_that(".hex_to_raw() round-trips the hex encoding vault_create_key() produces", {
  skip_if_not_installed("openssl")
  raw_in <- openssl::rand_bytes(32)
  hex <- paste(as.character(raw_in), collapse = "")
  expect_identical(.hex_to_raw(hex), raw_in)
})

test_that(".hex_to_raw() rejects odd-length or non-character input", {
  expect_error(.hex_to_raw("abc"))
  expect_error(.hex_to_raw(123))
  expect_error(.hex_to_raw(character(0)))
})

test_that("vault_set_token() sets the session only and writes no file by default", {
  withr::local_envvar(VAULT_TOKEN = NA)
  testthat::local_mocked_bindings(
    .confirm_write_token = function(...) stop("must not be asked to write"))
  expect_true(suppressMessages(vault_set_token("  hvs.abc\n")))
  expect_identical(Sys.getenv("VAULT_TOKEN"), "hvs.abc")
})

test_that("vault_set_token() asks for the token, and cancelling changes nothing", {
  withr::local_envvar(VAULT_TOKEN = "old")
  testthat::local_mocked_bindings(.is_interactive = function() TRUE, .ask_token = function() NULL)
  expect_message(expect_false(vault_set_token()), "nothing changed")
  expect_identical(Sys.getenv("VAULT_TOKEN"), "old")
  testthat::local_mocked_bindings(.ask_token = function() "hvs.pasted")
  expect_message(vault_set_token(), "this session")
  expect_identical(Sys.getenv("VAULT_TOKEN"), "hvs.pasted")
})

test_that("vault_set_token() saves to a file only when confirmed, keeping other lines", {
  withr::local_envvar(VAULT_TOKEN = NA)
  old <- c("SOME_OTHER_VAR=1", 'VAULT_ADDR="https://old"', 'VAULT_TOKEN="old"', "ANOTHER_VAR=2")
  renviron <- withr::local_tempfile(lines = old)
  testthat::local_mocked_bindings(.is_interactive = function() TRUE,
                                  .confirm_write_token = function(...) FALSE)
  expect_message(vault_set_token("hvs.new", renviron = renviron), "left unchanged")
  expect_identical(readLines(renviron), old)
  expect_identical(Sys.getenv("VAULT_TOKEN"), "hvs.new")

  testthat::local_mocked_bindings(.confirm_write_token = function(...) TRUE)
  expect_message(vault_set_token("hvs.new", renviron = renviron), "saved in")
  expect_identical(readLines(renviron), c(old[-3], 'VAULT_TOKEN="hvs.new"'))
})

test_that("vault_set_token() never writes or prompts in a script, and rejects a bad token", {
  withr::local_envvar(VAULT_TOKEN = "old")
  testthat::local_mocked_bindings(.is_interactive = function() FALSE)
  renviron <- withr::local_tempfile()
  expect_error(vault_set_token("hvs.abc", renviron = renviron), "interactive session")
  expect_false(file.exists(renviron))
  expect_error(vault_set_token(), "`token` is required")
  expect_error(vault_set_token("  "), "empty")
  expect_error(vault_set_token("a b"), "spaces")
  expect_identical(Sys.getenv("VAULT_TOKEN"), "old")
})

test_that("vault settings: options first, then VAULT_ADDR, clear errors, no built-in values", {
  withr::local_options(pseudoids.vault_addr = NULL, pseudoids.vault_mount = NULL,
                       pseudoids.vault_path = NULL)
  withr::local_envvar(VAULT_ADDR = "")
  expect_error(.vault_addr(), "vault_addr")
  withr::local_envvar(VAULT_ADDR = "https://env.example.org")
  expect_identical(.vault_addr(), "https://env.example.org")
  withr::local_options(pseudoids.vault_addr = "https://opt.example.org")
  expect_identical(.vault_addr(), "https://opt.example.org")

  expect_error(.vault_full_path("v1"), "vault_path")
  withr::local_options(pseudoids.vault_path = "team/keys")
  expect_identical(.vault_full_path("v1"), "secret/team/keys/v1")
  withr::local_options(pseudoids.vault_mount = "kv")
  expect_identical(.vault_full_path("v1"), "kv/team/keys/v1")
  expect_identical(.vault_full_path("v1", "a", "b"), "a/b/v1")
})

test_that("vault_connect() passes the address and reconnects when address or token change", {
  withr::defer({ .vault_cache$client <- NULL; .vault_cache$id <- NULL })
  withr::local_envvar(VAULT_TOKEN = "t1")
  seen <- character()
  testthat::local_mocked_bindings(
    .has_vaultr = function() TRUE,
    .new_vault_client = function(addr) { seen <<- c(seen, addr); list(addr = addr) })
  withr::local_options(pseudoids.vault_addr = "https://a.example.org")
  vault_connect(reconnect = TRUE)
  vault_connect()                                   # cached
  withr::local_options(pseudoids.vault_addr = "https://b.example.org")
  expect_identical(vault_connect()$addr, "https://b.example.org")
  withr::local_envvar(VAULT_TOKEN = "t2")
  vault_connect()
  expect_identical(seen, paste0("https://", c("a", "b", "b"), ".example.org"))
})

test_that("vault_connect() errors with an actionable message when the token is unset", {
  withr::local_envvar(VAULT_ADDR = "https://vault.example.org", VAULT_TOKEN = "")
  expect_error(vault_connect(reconnect = TRUE), "VAULT_TOKEN")
})

# --- gated: need a reachable test Vault instance (VAULT_ADDR/VAULT_TOKEN) ---

test_that("vault_create_key() writes a new key and refuses to overwrite it", {
  skip_if_no_vault_server()
  name <- paste0("test-", paste(sample(c(letters, 0:9), 12, replace = TRUE), collapse = ""))
  on.exit({
    vault <- vault_connect()
    vault$secrets$kv2$delete(.vault_full_path(name))
  }, add = TRUE)

  vault_create_key(name)
  expect_error(vault_create_key(name), "already exists")
})

test_that("vault_get_key() returns 32 raw bytes usable by hash_columns()", {
  skip_if_no_vault_server()
  name <- paste0("test-", paste(sample(c(letters, 0:9), 12, replace = TRUE), collapse = ""))
  on.exit({
    vault <- vault_connect()
    vault$secrets$kv2$delete(.vault_full_path(name))
  }, add = TRUE)

  vault_create_key(name)
  key <- vault_get_key(name)
  expect_true(is.raw(key))
  expect_length(key, 32)

  t <- local_duckdb_tbl(local_duckdb_con(), data.frame(cpf = "12345678909", stringsAsFactors = FALSE))
  expect_no_error(hash_columns(t, cpf, key = key))
})

test_that("vault_get_key() errors with an actionable message for an unknown name", {
  skip_if_no_vault_server()
  expect_error(vault_get_key("no-such-key-abc123"), "No key named")
})

test_that("vault_connect() says vaultr is missing instead of 'Could not reach Vault'", {
  withr::local_envvar(VAULT_ADDR = "https://x", VAULT_TOKEN = "t")
  withr::local_options(pseudoids.vault_path = "team/keys")
  .vault_cache$client <- NULL
  testthat::local_mocked_bindings(.has_vaultr = function() FALSE)
  expect_error(vault_connect(), "`vaultr` package is required")
  expect_error(vault_get_key("v1"), "`vaultr` package is required")
  expect_error(vault_create_key("v1"), "`vaultr` package is required")
})
