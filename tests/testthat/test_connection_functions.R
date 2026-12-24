# `conn` and `pool` can be functions, so that they can be used in config files

mock_elastic_conn <- function(){
  structure(
    list(ping = function() TRUE, host = "localhost", port = 9200),
    class = "Elasticsearch"
  )
}


new_sqlite_pool <- function(...){
  pool::dbPool(RSQLite::SQLite(), dbname = ":memory:", ...)
}


# AppenderDbi -------------------------------------------------------------

test_that("AppenderDbi: conn can be a function", {
  skip_if_not_installed("RSQLite")

  n_calls <- 0L
  connect <- function(){
    n_calls <<- n_calls + 1L
    DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  }

  app <- suppressMessages(AppenderDbi$new(conn = connect, table = "log"))
  lg <- lgr::Logger$new("test_conn_function", appenders = app, propagate = FALSE)
  lg$info("hello")

  expect_identical(n_calls, 1L)
  expect_s4_class(app$conn, "SQLiteConnection")
  expect_s3_class(app$layout, "LayoutSqlite")
  expect_identical(app$data$msg, "hello")
  expect_true(app$close_on_exit)
})


test_that("AppenderDbi: conn function must return a connection", {
  skip_if_not_installed("RSQLite")

  expect_error(
    AppenderDbi$new(conn = function() "foo", table = "log"),
    "`conn` is a function it must return a <DBIConnection>.*<character>"
  )
  expect_error(
    AppenderDbi$new(conn = function() stop("db is down"), table = "log"),
    "db is down"
  )
})


# AppenderElasticSearch ---------------------------------------------------

test_that("AppenderElasticSearch: conn can be a function", {
  skip_if_not_installed("elastic")

  created_with <- NULL
  local_mocked_bindings(
    index_exists = function(...) FALSE,
    index_create = function(conn, ...) created_with <<- conn,
    .package = "elastic"
  )

  n_calls <- 0L
  app <- AppenderElasticSearch$new(
    conn = function(){
      n_calls <<- n_calls + 1L
      mock_elastic_conn()
    },
    index = "log"
  )

  expect_identical(n_calls, 1L)
  expect_s3_class(app$conn, "Elasticsearch")
  expect_s3_class(created_with, "Elasticsearch")

  expect_error(
    AppenderElasticSearch$new(conn = function() NULL, index = "log"),
    "must return a <Elasticsearch>.*<NULL>"
  )
})


# AppenderPool ------------------------------------------------------------

test_that("AppenderPool: works with a pool of size 1", {
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("pool")

  pool <- new_sqlite_pool(maxSize = 1)
  on.exit(pool::poolClose(pool))

  app <- suppressMessages(AppenderPool$new(pool = pool, table = "log"))
  lg <- lgr::Logger$new("test_pool_size", appenders = app, propagate = FALSE)
  lg$info("hello")
  lg$info("world")

  expect_s3_class(app$layout, "LayoutSqlite")
  expect_identical(app$data$msg, c("hello", "world"))
  expect_identical(pool$counters$taken, 0)
})


test_that("AppenderPool: pool can be a function and stays open by default", {
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("pool")

  pool <- new_sqlite_pool()
  on.exit(pool::poolClose(pool))

  n_calls <- 0L
  get_pool <- function(){
    n_calls <<- n_calls + 1L
    pool
  }

  app <- suppressMessages(AppenderPool$new(pool = get_pool, table = "log"))
  lg <- lgr::Logger$new("test_pool_function", appenders = app, propagate = FALSE)
  lg$info("hello")
  expect_identical(n_calls, 1L)
  expect_identical(app$data$msg, "hello")

  rm(app, lg)
  gc()
  expect_true(pool$valid)

  # also if the constructor fails
  expect_error(
    AppenderPool$new(pool = get_pool, table = "new", layout = LayoutSqlite$new()),
    class = "AppenderConfigDoesNotMatchDbTableError"
  )
  expect_true(pool$valid)
})


test_that("AppenderPool: close_on_exit = TRUE closes the pool", {
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("pool")

  pool <- new_sqlite_pool()
  app <- suppressMessages(
    AppenderPool$new(pool = function() pool, table = "log", close_on_exit = TRUE)
  )
  expect_true(pool$valid)
  rm(app)
  gc()
  expect_false(pool$valid)

  # also if the constructor fails
  pool <- new_sqlite_pool()
  expect_error(
    AppenderPool$new(
      pool = function() pool,
      table = "log",
      layout = LayoutSqlite$new(),
      close_on_exit = TRUE
    ),
    class = "AppenderConfigDoesNotMatchDbTableError"
  )
  expect_false(pool$valid)
})


test_that("AppenderPool: pool function must return a pool", {
  skip_if_not_installed("pool")
  expect_error(
    AppenderPool$new(pool = function() 1, table = "log", close_on_exit = TRUE),
    "`pool` is a function it must return a <Pool>.*<numeric>"
  )
})
