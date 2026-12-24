test_that("AppenderDynatrace: appending works", {
  event <- lgr::LogEvent$new(
    logger = lgr::Logger$new("dummy"),
    level = 300,
    timestamp = structure(1541175573.9308, class = c("POSIXct", "POSIXt"), tzone = "UTC"),
    caller = NA_character_,
    msg = "foo bar"
  )

  # arrange
  app <- AppenderDynatrace$new(url = "http://foo.bar", api_key = "hashbaz")


  httr_response_mock <- function(req) {
    sent_request <<- req
    httr2::response(status_code = 204)
  }

  httr2::local_mocked_responses(httr_response_mock)

  # act
  app$append(event)

  # assert
  sent_body <- sent_request$body$data

  if (utils::packageVersion("lgr") >= "0.4.5.9000") {
    expected_body <- "[{\"loglevel\":\"warn\",\"timestamp\":1541175573931,\"log.logger\":\"dummy\",\"code.function\":null,\"content\":\"foo bar\",\"log.record.template\":\"foo bar\",\"log.raw_level\":\"warn\"}]"
  } else {
    expected_body <- "[{\"loglevel\":\"warn\",\"timestamp\":1541175573931,\"log.logger\":\"dummy\",\"code.function\":null,\"content\":\"foo bar\",\"log.raw_level\":\"warn\"}]"
  }

  expect_identical(sent_body, expected_body)

  if (utils::packageVersion("httr2") >= "1.1.2.9000") {
    headers <- httr2::req_get_headers(sent_request, "reveal")
  } else {
    headers <- sent_request$headers
  }

  expect_identical(headers[["Content-Type"]], "application/json; charset=utf-8")
  expect_identical(headers[["Authorization"]], "Api-Token hashbaz")
})


test_that("AppenderDynatrace: httr2_req_callback modifies the request", {
  sent_request <- NULL
  httr2::local_mocked_responses(function(req) {
    sent_request <<- req
    httr2::response(status_code = 204)
  })
  event <- lgr::LogEvent$new(lgr::Logger$new("dummy"), msg = "foo bar")
  callback <- function(req) httr2::req_url_query(req, foo = "bar")

  # set via constructor
  app <- AppenderDynatrace$new(
    url = "http://foo.bar",
    api_key = "hashbaz",
    httr2_req_callback = callback
  )
  expect_identical(app$httr2_req_callback, callback)
  app$append(event)
  expect_match(sent_request$url, "foo=bar", fixed = TRUE)

  # NULL removes the callback
  app$set_httr2_req_callback(NULL)
  expect_null(app$httr2_req_callback)
  app$append(event)
  expect_no_match(sent_request$url, "foo=bar", fixed = TRUE)

  # set via setter
  app$set_httr2_req_callback(callback)
  app$append(event)
  expect_match(sent_request$url, "foo=bar", fixed = TRUE)
})


test_that("AppenderDynatrace: invalid httr2_req_callbacks are rejected", {
  n_sent <- 0L
  httr2::local_mocked_responses(function(req) {
    n_sent <<- n_sent + 1L
    httr2::response(status_code = 204)
  })

  app <- AppenderDynatrace$new(
    url = "http://foo.bar",
    api_key = "hashbaz",
    flush_on_exit = FALSE
  )
  expect_error(app$set_httr2_req_callback("foo"), "is.function")

  # callback that forgets to return the request
  app$set_httr2_req_callback(function(req) NULL)
  event <- lgr::LogEvent$new(lgr::Logger$new("dummy"), msg = "foo bar")
  expect_error(app$append(event), "must return the modified httr2 request")
  expect_identical(n_sent, 0L)
})
