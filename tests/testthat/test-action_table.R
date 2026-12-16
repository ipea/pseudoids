test_that("helpers build a validated action table", {
  acts <- actions(
    action_hash(c("cpf", "nis"), type = c("cpf", NA)),
    action_hash("nome", type = "name"),
    action_hash("nasc", type = "date", format = "%d/%m/%Y"),
    action_remove_day("obito", format = "%Y%m%d"),
    action_remove(c("a", "b")),
    action_remove_day_month("uf")
  )
  expect_s3_class(acts, "action_table")
  expect_s3_class(acts, "data.frame")
  expect_named(acts, c("column", "action", "type", "format", "digits"))
  expect_identical(acts$column, c("cpf", "nis", "nome", "nasc", "obito", "a", "b", "uf"))
  expect_identical(acts$type[1:4], c("cpf", NA, "name", "date"))
  expect_identical(acts$format[4:5], c("%d/%m/%Y", "%Y%m%d"))
})

test_that("print shows the table and a count per action", {
  acts <- actions(action_hash("cpf", type = "cpf"), action_remove("nome"))
  out <- capture.output(print(acts))
  expect_match(out[1], "2 column actions")
  expect_match(out[1], "hash: 1")
  expect_match(out[1], "remove: 1")
  expect_true(any(grepl("cpf", out[-1])))
})

test_that("type/format placement rules are enforced when building", {
  expect_error(actions(action_remove("a") |> transform(type = "cpf")), "only applies to `hash`")
  expect_error(actions(action_hash("a", format = "%Y")), "`format` only applies")
  expect_error(actions(action_hash("a", type = "bogus")), "unknown normalization type")
  expect_error(actions(action_hash("a"), action_remove("a")), "more than once")
  expect_error(actions(), "at least one")
  expect_error(action_hash(character(0)), "character vector")
  expect_error(action_hash(c("a", "b"), type = c("cpf", "cnpj", "name")), "length 1 or one value")
})

test_that("a plain data.frame can be mixed in and a missing type/format column is filled", {
  acts <- actions(data.frame(column = "x", action = "Hash"), action_remove("y"))
  expect_identical(acts$action, c("hash", "remove"))
  expect_true(is.na(acts$type[1]))
})
