#' Report the values that become NULL (opt-in)
#'
#' Takes the same action table as [apply_actions()] and counts, for each column
#' that is hashed or has its date reduced, how many values were present before
#' and how many of them become `NULL`: bad CPFs or unparseable dates show up as
#' numbers instead of silently missing hashes. It runs one query per column over
#' the whole table, so it is a separate, opt-in step: [apply_actions()] does not
#' run it.
#'
#' `remove` rows are not reported. A `format` that matches no value shows as
#' `became_null` equal to `non_null_in`.
#'
#' @inheritParams apply_actions
#'
#' @return a data.frame with one row per reported column: `column`, `type` (the
#'   normalization type, `NA` for a hash without type, or the date action),
#'   `rows`, `non_null_in` and `became_null`.
#'
#' @examplesIf requireNamespace("duckdb", quietly = TRUE)
#' con <- DBI::dbConnect(duckdb::duckdb(config = list(threads = "2")))  # CRAN: 2 threads
#' DBI::dbWriteTable(con, "people", data.frame(
#'   cpf        = c("123.456.789-09", "111.111.111-11", NA),
#'   birth_date = c("03/12/1987", "1990-05", "15/01/2001")
#' ))
#' acts <- actions(
#'   action_hash("cpf", type = "cpf"),
#'   action_remove_day("birth_date", format = "%d/%m/%Y")
#' )
#' normalization_report(dplyr::tbl(con, "people"), acts)
#' DBI::dbDisconnect(con, shutdown = TRUE)
#' @export
normalization_report <- function(x, actions, missing_columns = c("error", "ignore")) {
  missing_columns <- match.arg(missing_columns)
  acts <- .check_actions_input(x, actions, "normalization_report")
  acts <- .match_columns(acts, x, missing_columns)
  acts <- acts[acts$action != "remove", , drop = FALSE]

  con <- dbplyr::remote_con(x)
  src <- dbplyr::sql_render(x)
  sql_types <- .sql_types(x)
  .check_plain_types(acts$column[acts$action == "hash" & is.na(acts$type)], sql_types)

  # count with the very expressions apply_actions() uses, so the numbers match
  rows <- lapply(seq_len(nrow(acts)), function(i) {
    col <- acts$column[i]
    action <- acts$action[i]
    type <- acts$type[i]
    fmt <- if (is.na(acts$format[i])) NULL else acts$format[i]
    dg <- if (is.na(acts$digits[i])) NULL else acts$digits[i]
    ident <- .quote_ident(col)
    expr <- if (action == "hash") {
      .hash_msg_sql(col, sql_types[[col]], type, fmt, dg)
    } else .date_part_sql(ident, sql_types[[col]], fmt, col, .date_outputs[[action]])
    r <- DBI::dbGetQuery(con, sprintf(
      "SELECT count(*) AS n, count(%s) AS n_in, count(%s) AS n_out FROM (%s)",
      ident, expr, src))
    data.frame(column = col, type = if (action == "hash") type else action, rows = r$n,
               non_null_in = r$n_in, became_null = r$n_in - r$n_out, stringsAsFactors = FALSE)
  })
  if (!length(rows)) {
    return(data.frame(column = character(), type = character(), rows = numeric(),
                      non_null_in = numeric(), became_null = numeric()))
  }
  do.call(rbind, rows)
}
