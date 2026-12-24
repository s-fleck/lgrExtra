new_test_sendmail <- function(...){
  AppenderSendmail$new(to = "to@example.com", from = "from@example.com", control = list(), ...)
}


test_that("subject_layout can be a format string", {
  skip_if_not_installed("sendmailR")

  sent_subject <- NULL
  local_mocked_bindings(
    sendmail = function(from, to, subject, ...) sent_subject <<- subject,
    .package = "sendmailR"
  )

  app <- new_test_sendmail(subject_layout = "[myapp] %L: %m")
  lg <- lgr::Logger$new("test_subject", appenders = app, propagate = FALSE)
  lg$fatal("oh no")
  expect_identical(sent_subject, "[myapp] FATAL: oh no")
})


test_that("subject_layout can still be a Layout", {
  skip_if_not_installed("sendmailR")
  lo <- lgr::LayoutFormat$new("%m")
  expect_identical(new_test_sendmail(subject_layout = lo)$subject_layout, lo)
})


test_that("subject_layout rejects everything else", {
  skip_if_not_installed("sendmailR")
  msg <- "must be a <Layout> or a format string"
  expect_error(new_test_sendmail(subject_layout = 1), msg)
  expect_error(new_test_sendmail(subject_layout = list(class = "LayoutFormat")), msg)
  expect_error(new_test_sendmail(subject_layout = c("a", "b")), msg)
})
