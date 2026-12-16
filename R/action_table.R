#' Build and check an action table
#'
#' An action table says what [apply_actions()] does with each column. Build it
#' on the fly with these helpers and print it to check it before running
#' anything:
#'
#' ```r
#' acts <- actions(
#'   action_hash("cpf", type = "cpf"),
#'   action_hash("nis", type = "nis"),
#'   action_hash("name", type = "name"),
#'   action_remove_day("birth_date", format = "%d/%m/%Y"),
#'   action_remove_day_month("hire_date"),
#'   action_remove(c("city_code", "city_name"))
#' )
#' acts
#' ```
#'
#' `apply_actions()` also accepts a plain data.frame with the same columns
#' (`column`, `action`, and optionally `type`, `format`, `digits`).
#'
#' | action | what it does |
#' |---|---|
#' | `hash` | keyed HMAC-SHA256 of the column; `type` (`cpf`, `cnpj`, `cnpj_base`, `cei`, `nis`, `name`, `org_name`, `date`) normalizes the value first, see [normalization]; `ident_raiz` cuts the last `digits` digits (check digits) first |
#' | `remove` | drops the column |
#' | `remove_day` | reduces a date column to `"YYYY-MM"` |
#' | `remove_day_month` | reduces a date column to `"YYYY"` |
#'
#' A column that is not listed is left as it is.
#'
#' @param ... action tables made by the `action_*()` helpers (or data.frames
#'   with the same columns).
#' @param column column name(s).
#' @param type for `action_hash()`: one of `"cpf"`, `"cnpj"`, `"cnpj_base"`,
#'   `"cei"`, `"nis"`, `"ident_raiz"`, `"name"`, `"org_name"`, `"date"`, or `NA` (hash the value as stored). One value or one per column.
#' @param format for `action_hash(type = "date")`, `action_remove_day()` and
#'   `action_remove_day_month()`: how the date is written, in `strptime` syntax,
#'   e.g. `"%d/%m/%Y"` (`05/03/2024`), `"%Y%m%d"` (`20240305`) or
#'   `"%Y-%m-%d %H:%M:%S"` (`2024-03-05 14:30:00`). Required for text and
#'   integer columns (the order of day and month is never guessed), not needed
#'   for `DATE` and `TIMESTAMP` columns. DuckDB reads it, so it does not depend
#'   on the operating system; see the
#'   [list of format codes](https://duckdb.org/docs/stable/sql/functions/dateformat).
#'   One value or one per column.
#'
#' @param digits for `action_hash(type = "ident_raiz")`: how many check digits to cut from the right of the
#'   code before hashing (e.g. `2` for the family code of the CadÚnico). Required for that type, and only for it.
#'   One value or one per column.
#'
#' @return a data.frame of class `action_table` with columns `column`,
#'   `action`, `type`, `format`, `digits`.
#' @name action_table
NULL

.action_cols <- c("column", "action", "type", "format", "digits")
.known_actions <- c("hash", "remove", "remove_day", "remove_day_month")
.date_actions <- c("remove_day", "remove_day_month")

# internal: one block of actions of the same kind, type/format recycled
.new_actions <- function(action, column, type = NA_character_, format = NA_character_, digits = NA_integer_) {
  if (!is.character(column) || length(column) == 0 || anyNA(column)) {
    stop("`column` must be a character vector of column names")
  }
  n <- length(column)
  recycle <- function(v, nm) {
    v <- as.character(v)
    if (!length(v) %in% c(1L, n)) stop("`", nm, "` must have length 1 or one value per column")
    rep_len(v, n)
  }
  dg <- suppressWarnings(as.numeric(recycle(digits, "digits")))
  if (any(!is.na(dg) & (dg < 1 | dg != round(dg)))) stop("`digits` must be whole numbers of at least 1")
  dg <- as.integer(dg)
  out <- data.frame(column = column, action = action,
                    type = recycle(type, "type"), format = recycle(format, "format"),
                    digits = dg, stringsAsFactors = FALSE)
  class(out) <- c("action_table", "data.frame")
  out
}

#' @rdname action_table
#' @export
action_hash <- function(column, type = NA_character_, format = NA_character_, digits = NA_integer_) {
  .new_actions("hash", column, type, format, digits)
}

#' @rdname action_table
#' @export
action_remove <- function(column) .new_actions("remove", column)

#' @rdname action_table
#' @export
action_remove_day <- function(column, format = NA_character_) {
  .new_actions("remove_day", column, format = format)
}

#' @rdname action_table
#' @export
action_remove_day_month <- function(column, format = NA_character_) {
  .new_actions("remove_day_month", column, format = format)
}

#' @rdname action_table
#' @export
actions <- function(...) {
  parts <- list(...)
  if (!length(parts)) stop("`actions()` needs at least one action_*() block")
  parts <- lapply(parts, function(p) {
    if (!is.data.frame(p)) stop("`actions()` takes action_*() blocks or data.frames")
    for (nm in setdiff(.action_cols, names(p))) {
      if (nm %in% c("column", "action")) stop("data.frame in `actions()` lacks column `", nm, "`")
      p[[nm]] <- if (nm == "digits") NA_integer_ else NA_character_
    }
    as.data.frame(p[.action_cols], stringsAsFactors = FALSE)
  })
  .validate_actions(do.call(rbind, parts))
}

# internal: validate an action table (data.frame from anywhere) and return it
# normalized: trimmed, lower-case action/type, blank -> NA, class action_table.
# Zero calls into the data: cheap x-independent checks first, so a typo never
# waits on a database round trip.
.validate_actions <- function(actions) {
  if (!all(c("column", "action") %in% names(actions))) {
    stop("`actions` must have `column` and `action` columns; got: ",
         paste(names(actions), collapse = ", "))
  }
  if (nrow(actions) == 0) {
    stop("`actions` has no rows - nothing to do (an empty action table is treated ",
         "as a mistake, not a silent no-op)")
  }
  opt <- function(nm) {
    v <- if (nm %in% names(actions)) trimws(as.character(actions[[nm]])) else rep(NA_character_, nrow(actions))
    v[!is.na(v) & !nzchar(v)] <- NA_character_
    v
  }
  col <- trimws(as.character(actions$column))
  act <- tolower(trimws(as.character(actions$action)))
  type <- tolower(opt("type"))
  format <- opt("format")
  digits <- suppressWarnings(as.numeric(opt("digits")))
  if ("digits" %in% names(actions) && any(is.na(digits) & !is.na(opt("digits")))) {
    stop("`digits` must be whole numbers of at least 1")
  }

  if ("keep" %in% act) {
    stop("the `keep` action was removed: leave the column out of the action table ",
         "(columns not listed are left as they are); found it on: ",
         paste(col[act == "keep"], collapse = ", "))
  }
  bad <- act[!act %in% .known_actions]
  if (length(bad)) {
    stop("`actions$action` has unrecognized value(s): ", paste(unique(bad), collapse = ", "),
         "\n  supported actions: ", paste(.known_actions, collapse = ", "))
  }
  if (anyDuplicated(col)) {
    stop("`actions$column` lists the same column more than once: ",
         paste(unique(col[duplicated(col)]), collapse = ", "))
  }
  bad_type <- setdiff(type[!is.na(type)], .norm_types)
  if (length(bad_type)) {
    stop("unknown normalization type(s): ", paste(bad_type, collapse = ", "),
         "\n  supported: ", paste(.norm_types, collapse = ", "))
  }
  if (any(!is.na(type) & act != "hash")) {
    stop("`type` only applies to `hash` rows; found it on: ",
         paste(col[!is.na(type) & act != "hash"], collapse = ", "))
  }
  bad_fmt <- !is.na(format) & !((act == "hash" & !is.na(type) & type == "date") | act %in% .date_actions)
  if (any(bad_fmt)) {
    stop("`format` only applies to `hash` rows with type = date and to `remove_day`/`remove_day_month` rows; ",
         "found it on: ", paste(col[bad_fmt], collapse = ", "))
  }
  bad_dg <- !is.na(digits) & !(act == "hash" & !is.na(type) & type == "ident_raiz")
  if (any(bad_dg)) {
    stop("`digits` only applies to `hash` rows with type = ident_raiz; found it on: ", paste(col[bad_dg], collapse = ", "))
  }
  need_dg <- act == "hash" & !is.na(type) & type == "ident_raiz" & is.na(digits)
  if (any(need_dg)) {
    stop("type = ident_raiz needs `digits` (how many check digits to cut); missing on: ", paste(col[need_dg], collapse = ", "))
  }
  if (any(!is.na(digits) & (digits < 1 | digits != round(digits)))) {
    stop("`digits` must be whole numbers of at least 1")
  }
  out <- data.frame(column = col, action = act, type = type, format = format,
                    digits = as.integer(digits), stringsAsFactors = FALSE)
  class(out) <- c("action_table", "data.frame")
  out
}

#' @export
print.action_table <- function(x, ...) {
  counts <- table(factor(x$action, levels = .known_actions))
  cat("<action table> ", nrow(x), " column action", if (nrow(x) != 1) "s", " (",
      paste(names(counts)[counts > 0], counts[counts > 0], sep = ": ", collapse = ", "), ")\n", sep = "")
  shown <- as.data.frame(unclass(x), stringsAsFactors = FALSE)
  shown[is.na(shown)] <- ""
  print(shown, row.names = FALSE, ...)
  invisible(x)
}
