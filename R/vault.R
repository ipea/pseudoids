# internal: session-cached vault_client(), so repeated vault_get_key()/
# vault_create_key() calls don't re-authenticate every time.
.vault_cache <- new.env(parent = emptyenv())

# internal: split out so tests can simulate a missing vaultr.
.has_vaultr <- function() requireNamespace("vaultr", quietly = TRUE)

# internal: the Vault settings are package options, so one organization sets
# them once (e.g. in .Rprofile) and no address or path is built into the package.
.vault_addr <- function() {
  addr <- getOption("pseudoids.vault_addr", Sys.getenv("VAULT_ADDR", ""))
  if (!is.character(addr) || length(addr) != 1 || is.na(addr) || !nzchar(addr)) {
    stop("the Vault address is not set. Set it once, e.g. in .Rprofile: ",
         'options(pseudoids.vault_addr = "https://vault.example.org"), ',
         "or set the VAULT_ADDR environment variable.")
  }
  addr
}

.vault_full_path <- function(name, mount = NULL, path = NULL) {
  stopifnot(is.character(name), length(name) == 1, nzchar(name))
  if (is.null(mount)) mount <- getOption("pseudoids.vault_mount", "secret")
  if (is.null(path)) path <- getOption("pseudoids.vault_path")
  if (is.null(path)) {
    stop("the Vault path of the keys is not set. Pass `path`, or set it once, ",
         'e.g. in .Rprofile: options(pseudoids.vault_path = "my-team/keys").')
  }
  file.path(mount, path, name)
}

# internal: authenticate to Vault via token auth. The token comes only from the
# VAULT_TOKEN environment variable - never accepted as a literal argument. See
# vault_set_token() for how VAULT_TOKEN gets there in the first place.
vault_connect <- function(reconnect = FALSE) {
  addr <- .vault_addr()
  token <- Sys.getenv("VAULT_TOKEN", "")
  if (!nzchar(token)) {
    stop("VAULT_TOKEN is not set. Run vault_set_token() and paste the token ",
         "from the website of your Vault (", addr, ").")
  }
  # the cached client belongs to one address and token: changing either must
  # not keep reading from the previous server
  id <- paste(openssl::sha256(paste(addr, token)))
  if (!isTRUE(reconnect) && !is.null(.vault_cache$client) && identical(.vault_cache$id, id)) {
    return(.vault_cache$client)
  }
  # vaultr is in Suggests: only Vault users need it. Checked outside the
  # tryCatch below, otherwise the message would read "Could not reach Vault".
  if (!.has_vaultr()) {
    stop("the `vaultr` package is required to use Vault keys; ",
         'install it with install.packages("vaultr").')
  }
  client <- tryCatch(
    .new_vault_client(addr),
    error = function(e) {
      stop("Could not reach Vault at ", addr, ": ", conditionMessage(e),
           "\n  Check the address and your network/VPN connection.")
    }
  )
  .vault_cache$client <- client
  .vault_cache$id <- id
  client
}

# internal: split out so tests can check the address without a Vault server.
.new_vault_client <- function(addr) vaultr::vault_client(login = "token", addr = addr)

# internal: inverse of `paste(as.character(<raw vector>), collapse = "")`
# (as.character() on a raw vector already gives its per-byte hex - that's
# how vault_create_key() encodes 32 random bytes for storage as text).
.hex_to_raw <- function(hex) {
  stopifnot(is.character(hex), length(hex) == 1, nzchar(hex), nchar(hex) %% 2 == 0)
  n <- nchar(hex)
  as.raw(strtoi(substring(hex, seq(1, n, 2), seq(2, n, 2)), 16L))
}

# internal: split out so tests can simulate an interactive session, the hidden
# prompt and the confirmation.
.is_interactive <- function() interactive()
.ask_token <- function() openssl::askpass("Paste your Vault token: ")
.confirm_write_token <- function(renviron) {
  isTRUE(utils::askYesNo(paste0("Save the token as plain text in ", renviron, "?"), default = FALSE))
}

#' Set the Vault token
#'
#' Copy the token from the website of your Vault (user menu, *Copy token*), run
#' `vault_set_token()` and paste it: the token is not shown on the screen nor
#' kept in the R history. It is set in the `VAULT_TOKEN` environment variable of
#' the current session, and no file is written. Run it again when the token
#' expires.
#'
#' To keep the token for the next sessions, name the file where to save it:
#' `vault_set_token(renviron = "~/.Renviron")`. The file is written only in an
#' interactive session and after you confirm. The token is saved as plain text:
#' protect the file like a password. In `"~/.Renviron"`, `~` is the home folder
#' of R, which on Windows is usually `Documents`:
#' `path.expand("~/.Renviron")` shows the full path.
#'
#' In a script, set the `VAULT_TOKEN` environment variable outside R, or pass
#' `token`; nothing can be saved to a file there.
#'
#' @param token the Vault token. `NULL` (default) asks for it, in an interactive
#'   session.
#' @param renviron `NULL` (default) to write no file, or the path of the file to
#'   save the token in, e.g. `"~/.Renviron"`.
#'
#' @return `TRUE` if the token was set, `FALSE` if the prompt was cancelled,
#'   invisibly. The token stays set in the session even if you do not confirm
#'   saving it.
#'
#' @seealso [vault_create_key()] for the address and path options.
#'
#' @examplesIf interactive()
#' vault_set_token()                            # this session only
#' vault_set_token(renviron = "~/.Renviron")    # also the next sessions
#' @export
vault_set_token <- function(token = NULL, renviron = NULL) {
  if (!is.null(renviron)) {
    stopifnot(is.character(renviron), length(renviron) == 1, nzchar(renviron))
    # no way around the confirmation, on purpose: CRAN allows writing in the
    # user's files only in interactive sessions and with confirmation
    if (!.is_interactive()) {
      stop("the token can be saved to a file only in an interactive session; ",
           "in a script set the VAULT_TOKEN environment variable.")
    }
  }
  if (is.null(token)) {
    if (!.is_interactive()) {
      stop("`token` is required in a non-interactive session; ",
           "or set the VAULT_TOKEN environment variable.")
    }
    token <- .ask_token()
    if (is.null(token)) {
      message("No token given; nothing changed.")
      return(invisible(FALSE))
    }
  }
  stopifnot(is.character(token), length(token) == 1, !is.na(token))
  token <- trimws(token)  # a pasted token may carry a space or a line break
  if (!nzchar(token) || grepl("[[:space:]\"]", token)) {
    stop("the token is empty or has spaces or quotes; copy it again from the Vault website")
  }

  Sys.setenv(VAULT_TOKEN = token)
  .vault_cache$client <- NULL
  if (is.null(renviron)) {
    message("VAULT_TOKEN set for this session.")
    return(invisible(TRUE))
  }
  renviron <- path.expand(renviron)
  if (!.confirm_write_token(renviron)) {
    message("VAULT_TOKEN set for this session only; ", renviron, " was left unchanged.")
    return(invisible(TRUE))
  }
  lines <- if (file.exists(renviron)) readLines(renviron) else character(0)
  lines <- lines[!grepl("^\\s*VAULT_TOKEN\\s*=", lines)]
  writeLines(c(lines, sprintf('VAULT_TOKEN="%s"', token)), renviron)
  message("VAULT_TOKEN set for this session and saved in ", renviron, ".")
  invisible(TRUE)
}

#' Create a new HMAC key in Vault
#'
#' Generates 32 random bytes (`openssl::rand_bytes(32)`), hex-encodes them,
#' and writes them to Vault's KV v2 store at `<mount>/<path>/<name>` -
#' refusing to overwrite an existing key under that name (`cas = 0`), since
#' overwriting a key silently breaks every past hash/join made with it.
#' Requires a Vault token with write access to `<mount>/<path>` (the admin
#' policy; package users only need read access, see [vault_get_key()]).
#'
#' @param name name of the key, e.g. `"v1"`. There is no default, so a script
#'   always says which key it uses. To rotate, create a new name (e.g. `"v2"`);
#'   an existing key is never overwritten.
#' @param mount Vault KV v2 mount point. `NULL` (default) uses the option
#'   `pseudoids.vault_mount`, or `"secret"` if it is not set.
#' @param path sub-path under `mount`. `NULL` (default) uses the option
#'   `pseudoids.vault_path`; it is an error if neither is set.
#'
#' @section Settings:
#' The address, mount and path are package options, so a team sets them once,
#' for example in `.Rprofile`:
#'
#' ```r
#' options(
#'   pseudoids.vault_addr  = "https://vault.example.org",
#'   pseudoids.vault_mount = "secret",
#'   pseudoids.vault_path  = "my-team/keys"
#' )
#' ```
#'
#' Without `pseudoids.vault_addr` the `VAULT_ADDR` environment variable
#' is used. The token comes only from `VAULT_TOKEN`, see [vault_set_token()].
#'
#' @return `name`, invisibly.
#'
#' @examples
#' \dontrun{
#' vault_set_token()       # first, see ?vault_set_token
#' vault_create_key("v1")
#' vault_create_key("v2")  # a new, separate key
#' }
#' @export
vault_create_key <- function(name, mount = NULL, path = NULL) {
  full_path <- .vault_full_path(name, mount, path)
  vault <- vault_connect()
  key_hex <- paste(as.character(openssl::rand_bytes(32)), collapse = "")
  tryCatch(
    vault$secrets$kv2$put(full_path, list(key = key_hex), cas = 0),
    error = function(e) {
      if (grepl("check-and-set", conditionMessage(e), ignore.case = TRUE)) {
        stop("A key named '", name, "' already exists at ", full_path,
             " and was NOT overwritten.\n",
             "  Overwriting a key silently breaks every past hash/join made with it -\n",
             "  choose a new name (e.g. \"v2\") instead.")
      }
      stop("Vault write failed at ", full_path, ": ", conditionMessage(e))
    }
  )
  invisible(name)
}

#' Fetch an HMAC key from Vault
#'
#' Reads the key written by [vault_create_key()] back from Vault's KV v2
#' store and hex-decodes it to the original 32 raw bytes, to be used as the
#' `key` of [apply_actions()]. It needs a token: run [vault_set_token()] first,
#' or set the `VAULT_TOKEN` environment variable.
#'
#' @inheritParams vault_create_key
#' @inheritSection vault_create_key Settings
#'
#' @return a raw vector (32 bytes).
#'
#' @examples
#' \dontrun{
#' vault_set_token()       # first: asks for your Vault token
#' key <- vault_get_key("v1")
#' tbl(con, "people") |> apply_actions(acts, key = key)
#' }
#' @export
vault_get_key <- function(name, mount = NULL, path = NULL) {
  full_path <- .vault_full_path(name, mount, path)
  vault <- vault_connect()
  key_hex <- tryCatch(
    vault$secrets$kv2$get(full_path, field = "key"),
    error = function(e) stop("Vault read failed at ", full_path, ": ", conditionMessage(e))
  )
  if (is.null(key_hex)) {
    stop("No key named '", name, "' found at ", full_path,
         " (Vault address: ", .vault_addr(), ").\n",
         "  Confirm the name with whoever created it, or create it with vault_create_key(\"",
         name, "\").")
  }
  .hex_to_raw(key_hex)
}
