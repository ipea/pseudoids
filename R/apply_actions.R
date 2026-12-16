#' Apply a table of per-column anonymization actions in one call
#'
#' Reads an **action table** mapping each column to an action and applies all
#' of them to a DuckDB lazy table, in one query: hashes the columns marked
#' `hash` (keyed HMAC-SHA256, see [hash_format]), drops the columns marked
#' `remove`, reduces the columns marked `remove_day` to `"YYYY-MM"` and those
#' marked `remove_day_month` to `"YYYY"`. Build the table with the helpers in
#' [action_table] (`actions()`, `action_hash()`, ...), or pass a data.frame
#' with the columns `column` and `action`, plus `type` and `format` for the rows
#' that need them.
#'
#' A `hash` row may have a `type`, which normalizes the value before hashing
#' (`cpf`, `cnpj`, `cnpj_base`, `cei`, `nis`, `name`, `org_name`, `date`; see
#' [normalization]), so the same real-world value always gives the same hash.
#' Dates stored as text or integers need a `format`, see [action_table].
#'
#' @section Columns that are not listed:
#' A column of `x` that is not in the action table is left as it is.
#'
#' @section Checks:
#' The shape of the action table, unknown actions, repeated columns, a missing
#' `key` and listed columns that are not in `x` are all checked before anything
#' is done, and stop with a message.
#'
#' @section Row order:
#' With `shuffle = TRUE` the rows are put in random order as a last step, so
#' the output cannot be lined up row by row with the original table (DuckDB
#' keeps the source order of a CSV or parquet scan by default). It does not
#' protect against matching on the columns that remain. The default is `FALSE`
#' because it sorts the whole result, which costs time and memory on large
#' tables. Keep `apply_actions()` as the last step of the pipeline: a later
#' `arrange()` replaces the shuffle.
#'
#' @param x a lazy table (`dbplyr` tbl) over a DuckDB connection. To use a
#'   data.frame, write it to DuckDB first (`DBI::dbWriteTable()`).
#' @param actions an action table: the result of [actions()] or a data.frame.
#' @param key the HMAC key, required if `actions` has a `hash` row. A raw
#'   vector, ideally 32 random bytes (`openssl::rand_bytes(32)`, or
#'   [vault_get_key()]), or a string, whose UTF-8 bytes are used.
#' @param missing_columns what to do with an action whose column is not in `x`:
#'   `"error"` (default) stops, `"ignore"` skips that action. Use `"ignore"` for
#'   files with several schema versions, where an old file lacks the newer
#'   columns.
#' @param shuffle put the rows in random order as a last step (default
#'   `FALSE`).
#' @param keep_original if `TRUE`, hashed columns keep their original clear
#'   values and the hash goes into a new column named `<column><suffix>`
#'   (default `FALSE`: the hash replaces the value). Useful when you derive
#'   another column from the original yourself; remember to drop the clear
#'   column before sharing.
#' @param suffix suffix of the new hash columns when `keep_original = TRUE`
#'   (default `"_hmac"`).
#'
#' @return `x` with all listed actions applied and, if `shuffle = TRUE`,
#'   its rows in random order.
#'
#' @examplesIf requireNamespace("duckdb", quietly = TRUE)
#' con <- DBI::dbConnect(duckdb::duckdb(config = list(threads = "2")))  # CRAN: 2 threads
#' DBI::dbWriteTable(con, "people", data.frame(
#'   cpf        = c("123.456.789-09", "98765432100"),
#'   name       = c("Maria da Silva", "Joana Souza"),
#'   birth_date = c("03/12/1987", "21/05/1990"),
#'   hire_date  = c("2015-03-01", "2020-11-30")
#' ))
#' acts <- actions(
#'   action_hash("cpf", type = "cpf"),
#'   action_remove("name"),
#'   action_remove_day("birth_date", format = "%d/%m/%Y"),
#'   action_remove_day_month("hire_date", format = "%Y-%m-%d")
#' )
#' key <- openssl::rand_bytes(32)   # keep a real key in a vault, see vault_get_key()
#' dplyr::tbl(con, "people") |> apply_actions(acts, key = key) |> dplyr::collect()
#' DBI::dbDisconnect(con, shutdown = TRUE)
#' @export
apply_actions <- function(x, actions, key = NULL, shuffle = FALSE,
                          keep_original = FALSE, suffix = "_hmac",
                          missing_columns = c("error", "ignore")) {
  missing_columns <- match.arg(missing_columns)
  if (!isTRUE(shuffle) && !isFALSE(shuffle)) stop("`shuffle` must be TRUE or FALSE")
  if (!isTRUE(keep_original) && !isFALSE(keep_original)) stop("`keep_original` must be TRUE or FALSE")
  if (!is.character(suffix) || length(suffix) != 1 || is.na(suffix) || !nzchar(suffix)) {
    stop("`suffix` must be a non-empty string")
  }

  # cheap checks first: nothing here queries the data
  acts <- .check_actions_input(x, actions, "apply_actions")
  if (any(acts$action == "hash") && is.null(key)) {
    stop("`key` is required because `actions` includes at least one `hash` row")
  }

  # only now touch `x`: confirm every listed column exists
  schema <- dplyr::collect(utils::head(x, 0L))
  acts <- .match_columns(acts, x, missing_columns)
  is_hash <- acts$action == "hash"
  hash_cols <- acts$column[is_hash]
  types_arg <- stats::setNames(acts$type[is_hash], hash_cols)
  types_arg <- types_arg[!is.na(types_arg)]
  formats_arg <- stats::setNames(acts$format[is_hash], hash_cols)
  formats_arg <- formats_arg[!is.na(formats_arg)]
  digits_arg <- stats::setNames(acts$digits[is_hash], hash_cols)
  digits_arg <- digits_arg[!is.na(digits_arg)]

  remove_cols <- acts$column[acts$action == "remove"]
  if (length(remove_cols)) x <- dplyr::select(x, -dplyr::all_of(remove_cols))
  for (action in names(.date_outputs)) {
    rows <- acts[acts$action == action, , drop = FALSE]
    if (!nrow(rows)) next
    fmts <- stats::setNames(rows$format, rows$column)
    x <- strip_day(x, dplyr::all_of(rows$column), formats = fmts[!is.na(fmts)],
                   out = .date_outputs[[action]])
  }

  if (length(hash_cols)) {
    if (keep_original) {
      # hash a copy, so the clear column survives next to its hash
      new_cols <- paste0(hash_cols, suffix)
      clash <- intersect(new_cols, colnames(schema))
      if (length(clash)) {
        stop("cannot add hash column(s) that already exist: ", paste(clash, collapse = ", "),
             "\n  choose another `suffix`")
      }
      copies <- stats::setNames(lapply(hash_cols, rlang::sym), new_cols)
      x <- dplyr::mutate(x, !!!copies)
      if (length(types_arg)) names(types_arg) <- paste0(names(types_arg), suffix)
      if (length(formats_arg)) names(formats_arg) <- paste0(names(formats_arg), suffix)
      if (length(digits_arg)) names(digits_arg) <- paste0(names(digits_arg), suffix)
      hash_cols <- new_cols
    }
    x <- hash_columns(x, dplyr::all_of(hash_cols), key = key,
                      types = types_arg, formats = formats_arg, digits = digits_arg)
  }

  # --- last step: break the link between output row position and source row
  # order, so the result can't be matched row by row against the original ---
  if (shuffle) x <- dplyr::arrange(x, dbplyr::sql("random()"))
  x
}

# internal: validate `x` and the action table, without querying the data
.check_actions_input <- function(x, actions, fun) {
  if (!is.data.frame(actions)) {
    stop("`actions` must be an action table (see actions()) or a data.frame")
  }
  acts <- .validate_actions(actions)
  if (!inherits(x, "tbl_lazy")) {
    stop(fun, "() works on a lazy DuckDB table; got `", paste(class(x), collapse = "/"), "`.\n",
         "  Write a data.frame to DuckDB first: DBI::dbWriteTable(con, \"name\", df); dplyr::tbl(con, \"name\")")
  }
  acts
}

# internal: error on, or drop, the actions whose column is not in `x`
.match_columns <- function(acts, x, missing_columns) {
  absent <- setdiff(acts$column, colnames(dplyr::collect(utils::head(x, 0L))))
  if (!length(absent)) return(acts)
  if (missing_columns == "error") {
    stop("`actions` lists column(s) not present in `x`: ", paste(absent, collapse = ", "),
         "\n  use `missing_columns = \"ignore\"` to skip actions on absent columns")
  }
  acts[!acts$column %in% absent, , drop = FALSE]
}
