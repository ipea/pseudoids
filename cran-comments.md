## Test environments

* Windows Server 2022, R 4.6.0: `R CMD check --as-cran --run-donttest` with the
  PDF manual, and again with `_R_CHECK_DEPENDS_ONLY_=true` (no Suggests)
* win-builder: R-release (4.6.2) and R-devel (2026-12-21 r91136)
* GitHub Actions: Ubuntu, Windows and macOS, R release

## R CMD check results

0 errors | 0 warnings | 1 note

* New submission.
* The spelling NOTE lists acronyms and names that are spelled out in the
  Description: CPF, CNPJ, CEI and NIS (Brazilian identifiers, with their
  Portuguese names), HMAC and SHA, and the authors of RFC 2104 (Krawczyk,
  Bellare, Canetti).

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
