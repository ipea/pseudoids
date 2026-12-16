## Test environments

* Windows Server 2022, R 4.6.1: `R CMD check --as-cran --run-donttest` with the
  PDF manual, and again with `_R_CHECK_DEPENDS_ONLY_=true` (no Suggests)
* TODO before submitting: win-builder (R-devel)

## R CMD check results

0 errors | 0 warnings | 1 note

* New submission.

## Notes for the reviewer

* CPF, CNPJ, CEI and NIS are the Brazilian identifiers explained in the
  Description. 'Pseudonymization' is the term of the privacy literature.
* `vault_create_key()` and `vault_get_key()` need a running 'HashiCorp Vault'
  server and a personal token, so their examples are in `\dontrun{}`.
* `vault_set_token()` writes a file only if the user names it, in an
  interactive session and after confirming. By default nothing is written.
* The package never installs or loads software. `?hash_format` documents an
  optional third-party 'DuckDB' extension that the user may install.
* 'duckdb' and 'vaultr' are in Suggests and used conditionally.
* Examples, tests and vignette limit 'DuckDB' to two threads.
