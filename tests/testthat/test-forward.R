test_that("forward is deprecated, once per session", {
  .globals$forward_warned <- FALSE
  on.exit(.globals$forward_warned <- FALSE)

  expect_warning(f <- forward(), "deprecated")
  expect_no_warning(forward())
  expect_snapshot(f)
  expect_true(is_forward(f))
})

test_that("a middleware that forwards carries on, a handler errors", {
  .globals$forward_warned <- TRUE
  on.exit(.globals$forward_warned <- FALSE)

  app <- Ambiorix$new()
  app$use(function(req, res) forward())
  app$get("/ok", function(req, res) res$send("ok"))
  app$get("/next", function(req, res) forward())
  app$error <- function(req, res, error) {
    res$status <- 500L
    res$send(conditionMessage(error))
  }

  expect_equal(serve(app, mockRequest(path = "/ok"))$body, "ok")

  resp <- serve(app, mockRequest(path = "/next"))
  expect_equal(resp$status, 500L)
  expect_match(resp$body, "can no longer `forward()`", fixed = TRUE)
})
