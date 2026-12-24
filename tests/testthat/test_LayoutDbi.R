test_that("col_types can be a named list", {
  expect_identical(
    LayoutSqlite$new(col_types = list(level = "integer", msg = "TEXT"))$col_types,
    LayoutSqlite$new(col_types = c(level = "integer", msg = "TEXT"))$col_types
  )

  expect_error(LayoutSqlite$new(col_types = list("integer")), "must be named")
  expect_error(LayoutSqlite$new(col_types = list(level = 1)), "character scalars")
  expect_error(LayoutSqlite$new(col_types = list(level = c("a", "b"))), "character scalars")
})


test_that("serialized_cols can be the name of one column", {
  skip_if_not_installed("RSQLite")

  app <- suppressMessages(AppenderDbi$new(
    conn = DBI::dbConnect(RSQLite::SQLite(), ":memory:"),
    table = "log",
    layout = LayoutSqlite$new(
      col_types = list(level = "integer", timestamp = "TEXT", msg = "TEXT", foo = "TEXT", fields = "TEXT"),
      serialized_cols = "fields"
    )
  ))
  lg <- lgr::Logger$new("test_serialized_cols", appenders = app, propagate = FALSE)
  lg$info("hello %s", "world", foo = "bar", n = 1L, x = list(a = 1))

  res <- app$data
  expect_identical(res$msg, "hello world")
  expect_identical(res$foo, "bar")

  fields <- jsonlite::fromJSON(res$fields)
  expect_identical(
    fields[order(names(fields))],
    list(foo = "bar", n = 1L, rawMsg = "hello %s")
  )
})


test_that("serialized_cols accepts only one name or a named list of Serializers", {
  s <- SerializerJson$new()
  expect_identical(
    LayoutDbi$new(serialized_cols = list(a = s, b = s))$serialized_cols,
    list(a = s, b = s)
  )
  expect_null(LayoutDbi$new(serialized_cols = NULL)$serialized_cols)

  msg <- "name of one column or a named list"
  expect_error(LayoutDbi$new(serialized_cols = c("a", "b")), msg)
  expect_error(LayoutDbi$new(serialized_cols = list(s)), msg)
  expect_error(LayoutDbi$new(serialized_cols = s), msg)
  expect_error(
    LayoutDbi$new(serialized_cols = list(fields = list(class = "SerializerJson"))),
    "'fields' is a <list>"
  )

  custom <- structure(list(serialize = function(event) "x"), class = "MySerializer")
  expect_error(LayoutDbi$new(serialized_cols = list(fields = custom)), "<MySerializer>")
})
