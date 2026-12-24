# Appenders in config files for lgr::load_config()

skip_if_no_config <- function(){
  skip_if_not("load_config" %in% getNamespaceExports("lgr"), "lgr does not support config files")
  skip_if_not_installed("yaml")
}


# Load a config that defines one appender, and return that appender. `...` are
# functions that the config refers to. Everything is reset when `env` exits.
load_test_config <- function(yaml, ..., env = parent.frame()){
  root <- lgr::get_logger()
  old <- list(threshold = root$threshold, appenders = root$appenders)
  funs <- list(...)
  list2env(funs, globalenv())

  do.call(on.exit, list(bquote({
    lgr::get_logger("cfgtest")$config(NULL)
    .(root)$config(NULL)
    .(root)$set_threshold(.(old$threshold))
    .(root)$set_appenders(.(old$appenders))
    rm(list = intersect(.(names(funs)), ls(globalenv())), envir = globalenv())
  }), add = TRUE), envir = env)

  cfg <- paste0(
    "appenders:\n  app:\n",
    paste0("    ", strsplit(trimws(yaml), "\n")[[1]], collapse = "\n"),
    "\nloggers:\n  root: {appenders: []}\n  cfgtest: {appenders: app, propagate: false}\n"
  )
  expect_true(lgr::validate_config(cfg))
  suppressMessages(lgr::load_config(cfg))
  lgr::get_logger("cfgtest")$appenders[["app"]]
}


test_that("config: AppenderDbi", {
  skip_if_no_config()
  skip_if_not_installed("RSQLite")

  app <- load_test_config('
class: lgrExtra::AppenderDbi
conn: { ref: lgrExtra_test_connect }
table: log
layout:
  class: lgrExtra::LayoutSqlite
  col_types:
    level: integer
    timestamp: TEXT
    msg: TEXT
    fields: TEXT
  serialized_cols: fields',
    lgrExtra_test_connect = function() DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  )

  lgr::get_logger("cfgtest")$info("hello", foo = "bar")
  expect_identical(app$data$msg, "hello")
  expect_identical(jsonlite::fromJSON(app$data$fields)$foo, "bar")
})


test_that("config: a failing connection leaves the loggers unchanged", {
  skip_if_no_config()
  skip_if_not_installed("RSQLite")

  before <- lgr::get_logger()$appenders
  yaml <- "class: lgrExtra::AppenderDbi\nconn: { ref: lgrExtra_test_fail }\ntable: log"
  fail <- function() stop("db is down")
  expect_error(load_test_config(yaml, lgrExtra_test_fail = fail), "db is down")
  expect_identical(lgr::get_logger()$appenders, before)

  expect_null(load_test_config(paste0(yaml, "\nenabled: false"), lgrExtra_test_fail = fail))
})


test_that("config: AppenderPool", {
  skip_if_no_config()
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("pool")

  pool <- pool::dbPool(RSQLite::SQLite(), dbname = ":memory:", maxSize = 1)
  on.exit(pool::poolClose(pool))

  app <- load_test_config("
class: lgrExtra::AppenderPool
pool: { ref: lgrExtra_test_pool }
table: log",
    lgrExtra_test_pool = function() pool
  )
  lgr::get_logger("cfgtest")$info("hello")
  expect_identical(app$data$msg, "hello")
})


test_that("config: AppenderDynatrace", {
  skip_if_no_config()
  skip_if_not_installed("httr2")

  sent <- NULL
  httr2::local_mocked_responses(function(req){
    sent <<- req
    httr2::response(status_code = 204)
  })

  load_test_config('
class: lgrExtra::AppenderDynatrace
url: http://foo.bar
api_key: hashbaz
flush_on_exit: false
layout:
  class: LayoutJson
  transform_event: { ref: "lgrExtra::transform_event_dynatrace" }
  timestamp_fmt: { ref: "lgrExtra::as_unix_epoch_ms" }
  transform_event_names:
    content: msg
    loglevel: level')

  lgr::get_logger("cfgtest")$info("hello")
  body <- jsonlite::fromJSON(rawToChar(as.raw(charToRaw(sent$body$data))))
  expect_identical(body$content, "hello")
  expect_identical(body$loglevel, "info")
})


test_that("config: AppenderSendmail", {
  skip_if_no_config()
  skip_if_not_installed("sendmailR")

  sent_subject <- NULL
  local_mocked_bindings(
    sendmail = function(from, to, subject, ...) sent_subject <<- subject,
    .package = "sendmailR"
  )

  load_test_config('
class: lgrExtra::AppenderSendmail
to: to@example.com
from: from@example.com
control: { smtpServer: mail.example.com }
subject_layout: "[myapp] %L: %m"')

  lgr::get_logger("cfgtest")$fatal("oh no")
  expect_identical(sent_subject, "[myapp] FATAL: oh no")
})


test_that("config: AppenderElasticSearch", {
  skip_if_no_config()
  skip_if_not_installed("elastic")
  local_mocked_bindings(index_exists = function(...) TRUE, .package = "elastic")

  app <- load_test_config("
class: lgrExtra::AppenderElasticSearch
conn: { ref: lgrExtra_test_elastic }
index: log",
    lgrExtra_test_elastic = function(){
      structure(list(ping = function() TRUE), class = "Elasticsearch")
    }
  )
  expect_s3_class(app, "AppenderElasticSearch")
  expect_s3_class(app$conn, "Elasticsearch")
})


test_that("config: AppenderAWSCloudWatchLog", {
  skip_if_no_config()
  skip_if_not_installed("paws.management")

  region <- NULL
  local_mocked_bindings(
    cloudwatchlogs = function(config){
      region <<- config$region
      list(create_log_group = function(...) NULL)
    },
    .package = "paws.management"
  )

  app <- load_test_config("
class: lgrExtra::AppenderAWSCloudWatchLog
log_group_name: my-app
paws_config: { region: eu-central-1 }")
  expect_s3_class(app, "AppenderAWSCloudWatchLog")
  expect_identical(app$log_group_name, "my-app")
  expect_identical(region, "eu-central-1")
})


test_that("config: AppenderPushbullet", {
  skip_if_no_config()
  skip_if_not_installed("RPushbullet")

  app <- load_test_config('
class: lgrExtra::AppenderPushbullet
apikey: abc
subject_layout: "%m"')
  expect_s3_class(app, "AppenderPushbullet")
  expect_identical(app$subject_layout$fmt, "%m")
})


test_that("config: AppenderGmail", {
  skip_if_no_config()
  skip_if_not_installed("gmailr")

  app <- load_test_config('
class: lgrExtra::AppenderGmail
to: to@example.com
from: from@example.com
subject_layout: "%m"')
  expect_s3_class(app, "AppenderGmail")
  expect_identical(app$subject_layout$fmt, "%m")
})


test_that("config: AppenderSyslog", {
  skip_if_no_config()
  skip_if_not_installed("rsyslog")

  app <- load_test_config("
class: lgrExtra::AppenderSyslog
identifier: my-app
syslog_levels: { ERR: [fatal, error], INFO: info, DEBUG: [debug, trace] }")
  expect_s3_class(app, "AppenderSyslog")
  expect_identical(
    app$syslog_levels,
    c(ERR = 100L, ERR = 200L, INFO = 400L, DEBUG = 500L, DEBUG = 600L)
  )
})
