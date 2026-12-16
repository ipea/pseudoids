#' Package options and environment variables
#'
#' Every setting of the package, in one place. Set options with `options()`,
#' for example in `.Rprofile`. A value is checked when it is used, not when it
#' is set: a wrong value stops at the next call that needs it.
#'
#' | option | values | default | see |
#' |---|---|---|---|
#' | `pseudoids.bytes` | whole number from 10 to 32: size of the hash | `16` | [hash_format] |
#' | `pseudoids.output` | `"blob"` or `"hex"`: type of the hash | `"blob"` | [hash_format] |
#' | `pseudoids.backend` | `"auto"`, `"sql"` or `"crypto"`: how the hash is computed | `"auto"` | [hash_format] |
#' | `pseudoids.vault_addr` | address of the Vault server | `VAULT_ADDR` | [vault_create_key()] |
#' | `pseudoids.vault_mount` | Vault KV v2 mount point | `"secret"` | [vault_create_key()] |
#' | `pseudoids.vault_path` | path of the keys under the mount | none, required for Vault | [vault_create_key()] |
#'
#' | environment variable | use |
#' |---|---|
#' | `VAULT_TOKEN` | the Vault token, see [vault_set_token()] |
#' | `VAULT_ADDR` | address of the Vault server, if the option is not set |
#'
#' @name package_options
NULL
