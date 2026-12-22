# a promise that resolves to `value` on a later tick of the event loop
later_value <- function(value) {
  promises::promise(function(resolve, reject) {
    later::later(function() resolve(value), 0.01)
  })
}

call_async <- function(app, path = "/") {
  serve(app, mockRequest(path = path))
}

test_that("the chain waits for an async middleware", {
  app <- Ambiorix$new()
  steps <- character()

  app$use(function(req, res) {
    promises::then(later_value("async"), function(value) {
      steps <<- c(steps, "first")
      req$value <- value
    })
  })

  app$use(function(req, res) {
    steps <<- c(steps, "second")
  })

  app$get("/", function(req, res) {
    steps <<- c(steps, "handler")
    res$send(req$value)
  })

  resp <- call_async(app)
  expect_equal(resp$body, "async")
  expect_equal(steps, c("first", "second", "handler"))
})

test_that("an async middleware that resolves to a response ends the chain", {
  app <- Ambiorix$new()
  reached <- FALSE

  app$use(function(req, res) {
    promises::then(later_value(401L), function(status) {
      res$status <- status
      res$send("unauthorised")
    })
  })

  app$get("/", function(req, res) {
    reached <<- TRUE
    res$send("ok")
  })

  resp <- call_async(app)
  expect_equal(resp$status, 401L)
  expect_equal(resp$body, "unauthorised")
  expect_false(reached)
})

test_that("an error in or after an async middleware is answered by the error handler", {
  rejects <- Ambiorix$new()
  rejects$use(function(req, res) {
    promises::then(later_value(1L), function(value) stop("boom"))
  })
  rejects$get("/", function(req, res) res$send("ok"))
  rejects$error <- function(req, res, error) {
    res$status <- 500L
    res$send(conditionMessage(error))
  }

  resp <- call_async(rejects)
  expect_equal(resp$status, 500L)
  expect_equal(resp$body, "boom")

  throws <- Ambiorix$new()
  throws$use(function(req, res) later_value(1L))
  throws$get("/", function(req, res) stop("late"))
  throws$error <- function(req, res, error) {
    res$status <- 500L
    res$send(conditionMessage(error))
  }

  resp <- call_async(throws)
  expect_equal(resp$status, 500L)
  expect_equal(resp$body, "late")
})

test_that("the handler waits for an async parameter middleware", {
  app <- Ambiorix$new()

  app$param("id", function(req, res, value, name) {
    promises::then(later_value(toupper(value)), function(user) {
      req$user <- user
    })
  })

  app$get("/users/:id", function(req, res) {
    res$send(req$user)
  })

  expect_equal(call_async(app, "/users/abc")$body, "ABC")
})

test_that("an async `forward()` is an error", {
  .globals$forward_warned <- TRUE
  on.exit(.globals$forward_warned <- FALSE)

  app <- Ambiorix$new()
  app$get("/", function(req, res) later_value(forward()))
  app$error <- function(req, res, error) {
    res$status <- 500L
    res$send(conditionMessage(error))
  }

  resp <- call_async(app)
  expect_equal(resp$status, 500L)
  expect_match(resp$body, "can no longer `forward()`", fixed = TRUE)
})

test_that("the handler waits for an async route middleware", {
  app <- Ambiorix$new()

  app$get(
    "/",
    function(req, res) res$send(req$value),
    middleware = function(req, res) {
      promises::then(later_value("async"), function(value) {
        req$value <- value
      })
    }
  )

  expect_equal(call_async(app)$body, "async")
})
