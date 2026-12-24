context("SerializerJson")


test_that("SerializerJson works as expected", {
  x <- lgr::LogEvent$new(msg = "test", logger = lgr::lgr, x1 = LETTERS, x2 = "blubb", x3 = iris)
  s <- SerializerJson$new()
  s$serialize(x)

  r <- jsonlite::fromJSON(s$serialize(x))
  expect_true("x1" %in% names(r))
  expect_false("x3" %in% names(r))
})




test_that("SerializerJson drops the largest fields if max_nchar is exceeded", {
  long <- strrep("x", 3000)
  x <- lgr::LogEvent$new(
    msg = "test", logger = lgr::lgr, a = 1, big = long, medium = strrep("y", 50), b = "z"
  )
  x$rawMsg <- NULL
  ser <- function(max_nchar) SerializerJson$new(max_nchar = max_nchar)$serialize(x)

  # no limit by default
  expect_silent(full <- SerializerJson$new()$serialize(x))
  expect_identical(jsonlite::fromJSON(full)$big, long)

  # the limit is inclusive
  expect_silent(ser(nchar(full)))
  expect_warning(r <- ser(nchar(full) - 1), "'big'$")
  expect_setequal(names(jsonlite::fromJSON(r)), c("a", "medium", "b"))

  expect_warning(r <- ser(20), "'big', 'medium'$")
  expect_identical(jsonlite::fromJSON(r), list(a = 1L, b = "z"))

  # nothing fits
  expect_warning(r <- ser(3), "'big', 'medium'")
  expect_identical(r, NA_character_)

  expect_error(SerializerJson$new(max_nchar = "a"), "max_nchar")
})




test_that("AppenderDbi stores events that exceed max_nchar", {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con))

  lo <- LayoutSqlite$new(
    col_types = c(level = "integer", msg = "TEXT", fields = "TEXT"),
    serialized_cols = list(
      fields = SerializerJson$new(
        cols_exclude = c("level", "timestamp", "logger", "caller", "msg", "rawMsg"),
        max_nchar = 20
      )
    )
  )
  l <- Logger$new(
    "test/max_nchar",
    appenders = list(db = AppenderDbi$new(con, table = "log", layout = lo, buffer_size = 0)),
    propagate = FALSE
  )

  expect_warning(l$info("hello", big = strrep("x", 50), b = "z"), "'big'")
  res <- DBI::dbGetQuery(con, "select msg, fields from log")
  expect_identical(res$msg, "hello")
  expect_identical(res$fields, '{"b":"z"}')
})




test_that("unpack_json_cols works", {

  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con))

  lo <- LayoutDbi$new(
    col_types = c(
      level = "integer",
      timestamp = "TEXT",
      logger = "TEXT",
      caller = "TEXT",
      msg = "TEXT",
      fields = "TEXT",
      fields2 = "TEXT"
    ),

    serialized_cols = list(
      "fields"  = SerializerJson$new(),
      "fields2" = SerializerJson$new(col_filter = function(.) length(.) < 2)
    )
  )

  l <- Logger$new(
    "test/unpack_json",
    appenders = list(db = AppenderDbi$new(con, table = "unpack_json", layout = lo)),
    propagate = FALSE
  )

  l$info("blah blah", letters = letters)
  l$info("blah blah", letters = LETTERS)
  l$info("blah blah", foo = "bar", letters = "a")
  l$appenders$db$flush()


  dd <- l$appenders$db$data

  res <- unpack_json_cols(dd, cols = c("fields", "fields2"))

  expect_true(is.integer(res$level))
  expect_true(is_POSIXct(res$timestamp))
  expect_true(is.character(res$logger))
  expect_true(is.character(res$caller))
  expect_true(is.character(res$msg))
  expect_true(is.list(res$letters))
  expect_true(is.character(res$foo))


})
