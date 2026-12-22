test_that("Ambiorix", {
  global_serialiser <- getOption("AMBIORIX_SERIALISER")
  on.exit(
    expr = options(AMBIORIX_SERIALISER = global_serialiser),
    add = TRUE
  )
  old_log <- .globals$log
  on.exit(.globals$log <- old_log, add = TRUE)

  # default
  app <- Ambiorix$new()
  expect_s3_class(app, "Ambiorix")

  # bindings
  app <- Ambiorix$new()
  app$port <- 3000L
  app$host <- "xxx"
  expect_equal(app$port, 3000L)
  expect_equal(app$host, "xxx")

  # set
  app <- Ambiorix$new(
    port = 8080L,
    host = "127.0.0.1",
    log = FALSE
  )

  app$static("www")
  expect_equal(app$port, 8080L)
  expect_equal(app$host, "127.0.0.1")

  expect_error(app$set_404("error"))
  expect_error(app$set_404(function(req) {}))
  expect_s3_class(
    app$set_404(function(req, res) {
      res$send("Errr")
    }),
    "Ambiorix"
  )

  expect_error(app$serialiser("error"))
  expect_s3_class(
    app$serialiser(function(data) {
      return("data")
    }),
    "Ambiorix"
  )
})

test_that("the `not_found` and `on_stop` fields only take functions", {
  app <- Ambiorix$new()

  default <- app$not_found
  expect_error(app$not_found <- "notfn", "`not_found` must be a function")
  expect_error(
    app$not_found <- function(req) NULL,
    "`not_found` must be a function"
  )
  expect_error(app$not_found <- NULL, "`not_found` must be a function")
  expect_identical(app$not_found, default)

  handler <- function(req, res) {
    res$send("nope")
  }
  app$not_found <- handler
  expect_identical(app$not_found, handler)

  expect_null(app$on_stop)
  expect_error(app$on_stop <- "notfn", "`on_stop` must be a function")

  callback <- function() NULL
  app$on_stop <- callback
  expect_identical(app$on_stop, callback)

  app$on_stop <- NULL
  expect_null(app$on_stop)
})
