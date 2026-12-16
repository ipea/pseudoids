# helper: the shared fixture as a lazy DuckDB table
pessoa_tbl <- function(con, name = "pessoa") local_duckdb_tbl(con, pessoa_df(), name)

test_that("combined hash+remove+remove_day matches chaining the primitives manually", {
  con <- local_duckdb_con()
  t <- pessoa_tbl(con)
  key <- charToRaw("some-key")
  actions <- data.frame(
    column = c("cpf", "nome_mae", "data_nascimento"),
    action = c("hash", "remove", "remove_day"),
    stringsAsFactors = FALSE
  )

  result <- dplyr::collect(apply_actions(t, actions, key = key))

  manual <- t |>
    dplyr::select(-nome_mae) |>
    strip_day(data_nascimento) |>
    hash_columns(cpf, key = key) |>
    dplyr::collect()

  expect_identical(result, manual)
})

test_that("helper-built table gives the same result as the equivalent data.frame", {
  con <- local_duckdb_con()
  t <- pessoa_tbl(con)
  key <- charToRaw("some-key")
  actions <- data.frame(column = c("cpf", "nome_mae"), action = c("hash", "remove"),
                        stringsAsFactors = FALSE)
  from_df <- dplyr::collect(apply_actions(t, actions, key = key))
  from_helpers <- dplyr::collect(apply_actions(
    t, actions(action_hash("cpf"), action_remove("nome_mae")), key = key))

  expect_identical(from_helpers, from_df)
})

test_that("the hash-format options apply to apply_actions() too", {
  con <- local_duckdb_con()
  t <- pessoa_tbl(con)
  withr::local_options(pseudoids.bytes = 12, pseudoids.output = "hex")
  out <- dplyr::collect(apply_actions(t, actions(action_hash("cpf")), key = "k"))
  expect_identical(nchar(out$cpf[1]), 24L)
})

test_that("the removed keep action errors and says what to do", {
  expect_error(actions(data.frame(column = "cpf", action = "keep")), "leave the column out")
})

test_that("remove_day_month reduces dates to the year, next to remove_day", {
  con <- local_duckdb_con()
  df <- data.frame(a = as.Date(c("1987-12-05", NA)), b = c("05/12/1987", "1990-05"),
                   c = c("05/12/1987", "x"), stringsAsFactors = FALSE)
  acts <- actions(action_remove_day_month(c("a", "b"), format = c(NA, "%d/%m/%Y")),
                  action_remove_day("c", format = "%d/%m/%Y"))
  out <- dplyr::collect(apply_actions(local_duckdb_tbl(con, df), acts))
  expect_identical(out$a, c("1987", NA))
  expect_identical(out$b, c("1987", NA))
  expect_identical(out$c, c("1987-12", NA))
})

test_that("keep_original = TRUE keeps the clear column next to the hash", {
  con <- local_duckdb_con()
  t <- pessoa_tbl(con)
  withr::local_options(pseudoids.output = "hex")
  acts <- actions(action_hash("cpf", type = "cpf"))

  replaced <- dplyr::collect(apply_actions(t, acts, key = "k"))
  kept <- dplyr::collect(apply_actions(t, acts, key = "k", keep_original = TRUE))

  expect_identical(kept$cpf, pessoa_df()$cpf)                 # clear value survives
  expect_identical(kept$cpf_hmac, replaced$cpf)               # same hash as replacing
  custom <- dplyr::collect(apply_actions(t, acts, key = "k", keep_original = TRUE, suffix = "_h"))
  expect_true("cpf_h" %in% names(custom))
  # an existing column with the target name is never overwritten
  DBI::dbWriteTable(con, "clash", data.frame(cpf = "1", cpf_hmac = "x", stringsAsFactors = FALSE))
  expect_error(apply_actions(dplyr::tbl(con, "clash"), acts, key = "k", keep_original = TRUE),
               "already exist")
  expect_error(apply_actions(t, acts, key = "k", keep_original = "yes"), "keep_original")
  expect_error(apply_actions(t, acts, key = "k", keep_original = TRUE, suffix = ""), "suffix")
})

test_that("validation runs cheap/x-independent checks first: unrecognized action beats missing column", {
  con <- local_duckdb_con()
  t <- pessoa_tbl(con)
  actions <- data.frame(column = c("id", "typo_col"), action = c("bogus", "hash"),
                        stringsAsFactors = FALSE)
  expect_error(apply_actions(t, actions, key = "k"), "unrecognized value.*bogus")
})

test_that("actions must be an action table or data.frame (a CSV path is not accepted)", {
  con <- local_duckdb_con()
  expect_error(apply_actions(pessoa_tbl(con), 123), "action table")
  expect_error(apply_actions(pessoa_tbl(con), "actions.csv"), "action table")
})

test_that("actions must have column/action fields", {
  con <- local_duckdb_con()
  actions <- data.frame(col = "id", act = "remove", stringsAsFactors = FALSE)
  expect_error(apply_actions(pessoa_tbl(con), actions), "column.*action")
})

test_that("an empty action table is an error, not a silent no-op", {
  con <- local_duckdb_con()
  actions <- data.frame(column = character(0), action = character(0), stringsAsFactors = FALSE)
  expect_error(apply_actions(pessoa_tbl(con), actions), "no rows")
})

test_that("duplicate column entries are rejected", {
  con <- local_duckdb_con()
  actions <- data.frame(column = c("id", "id"), action = c("hash", "remove"),
                        stringsAsFactors = FALSE)
  expect_error(apply_actions(pessoa_tbl(con), actions, key = "k"), "more than once")
})

test_that("a hash action without a key is rejected", {
  con <- local_duckdb_con()
  expect_error(apply_actions(pessoa_tbl(con), actions(action_hash("cpf"))), "`key` is required")
})

test_that("a listed column absent from x is rejected", {
  con <- local_duckdb_con()
  expect_error(apply_actions(pessoa_tbl(con), actions(action_remove("nonexistent"))),
               "not present in")
})

test_that("action values are case-insensitive and whitespace-trimmed", {
  con <- local_duckdb_con()
  actions <- data.frame(column = "nome_mae", action = " Remove ", stringsAsFactors = FALSE)
  result <- dplyr::collect(apply_actions(pessoa_tbl(con), actions))
  expect_false("nome_mae" %in% names(result))
})

test_that("a data column not listed in the action table passes through untouched", {
  con <- local_duckdb_con()
  df <- pessoa_df()
  result <- dplyr::collect(apply_actions(pessoa_tbl(con), actions(action_remove("nome_mae"))))
  expect_identical(result$id, df$id)
  expect_identical(result$cpf, df$cpf)
  expect_identical(result$data_nascimento, df$data_nascimento)
})

test_that("a local data.frame is rejected with instructions to use DuckDB", {
  expect_error(apply_actions(pessoa_df(), actions(action_remove("nome_mae"))), "lazy DuckDB table")
})

test_that("shuffle = TRUE reorders the rows in-engine without changing them", {
  con <- local_duckdb_con()
  df <- data.frame(id = 1:200, nome = sprintf("n%03d", 1:200), stringsAsFactors = FALSE)
  lazy <- apply_actions(local_duckdb_tbl(con, df), actions(action_remove("nome")), shuffle = TRUE)

  expect_s3_class(lazy, "tbl_lazy")
  expect_match(as.character(dbplyr::sql_render(lazy)), "ORDER BY random()", fixed = TRUE)
  result <- dplyr::collect(lazy)
  expect_false(identical(result$id, df$id))
  expect_identical(sort(result$id), df$id)
})

test_that("the default (shuffle = FALSE) keeps the source row order and adds no sort", {
  con <- local_duckdb_con()
  df <- data.frame(id = 1:200, nome = sprintf("n%03d", 1:200), stringsAsFactors = FALSE)
  lazy <- apply_actions(local_duckdb_tbl(con, df), actions(action_remove("nome")))

  expect_no_match(as.character(dbplyr::sql_render(lazy)), "random()", fixed = TRUE)
  expect_identical(dplyr::collect(lazy)$id, df$id)
})

test_that("shuffle must be TRUE or FALSE", {
  con <- local_duckdb_con()
  expect_error(apply_actions(pessoa_tbl(con), actions(action_remove("nome_mae")), shuffle = "yes"),
               "`shuffle` must be TRUE or FALSE")
})

test_that("item 5: missing_columns = 'ignore' skips actions on absent columns; default still errors", {
  con <- local_duckdb_con()
  t <- local_duckdb_tbl(con, pessoa_df())
  acts <- actions(action_remove("nome_mae"), action_hash("cpf_novo", type = "cpf"),
                  action_remove_day("dt_nova", format = "%d/%m/%Y"), action_hash("cpf", type = "cpf"))
  expect_error(apply_actions(t, acts, key = "k"), "not present in")
  expect_error(apply_actions(t, acts, key = "k"), "missing")
  out <- dplyr::collect(apply_actions(t, acts, key = as.raw(1:32), missing_columns = "ignore"))
  expect_false("nome_mae" %in% names(out))
  expect_false(any(c("cpf_novo", "dt_nova") %in% names(out)))
  expect_false(identical(out$cpf, pessoa_df()$cpf))  # cpf was hashed
  # everything absent: nothing to do, the table comes back as is
  only <- actions(action_remove("zzz"))
  expect_identical(colnames(dplyr::collect(apply_actions(t, only, missing_columns = "ignore"))), names(pessoa_df()))
  expect_error(apply_actions(t, acts, key = "k", missing_columns = "x"), "should be one of")
})
