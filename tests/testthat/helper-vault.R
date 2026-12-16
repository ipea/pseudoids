# Gate for tests that need a real, reachable Vault instance. Most CI/dev
# machines won't have VAULT_ADDR/VAULT_TOKEN configured, so these tests skip
# rather than fail - set both env vars to point at a disposable test Vault
# to actually exercise vault_create_key()/vault_get_key() end to end.
skip_if_no_vault_server <- function() {
  testthat::skip_if_not_installed("vaultr")
  testthat::skip_if(is.null(getOption("pseudoids.vault_path")), "vault_path option unset")
  testthat::skip_if(
    identical(Sys.getenv("VAULT_ADDR"), "") || identical(Sys.getenv("VAULT_TOKEN"), ""),
    "no reachable test Vault server configured (VAULT_ADDR/VAULT_TOKEN unset)"
  )
}
