test_that("Route", {
  r <- Route$new(path = "/:id")$compile()

  expect_equal(r$full_path, "/:id")
  expect_equal(r$params, "id")
})

test_that("Route params match one segment", {
  app <- Ambiorix$new()
  app$get("/users/:res", function(req, res) res$send(req$params$res))

  status <- function(path) serve(app, mockRequest(path = path))$status

  expect_equal(status("/users/1"), 200L)
  expect_equal(status("/users/2/3"), 404L)
  expect_equal(status("/users/1/"), 404L)
  expect_equal(status("/users/"), 404L)
})

test_that("Route ignores a trailing slash", {
  r <- Route$new(path = "/users/:res/")$compile()
  expect_equal(r$full_path, "/users/:res")

  # a router's `/` route
  r <- Route$new(path = "/")$compile("/orgs/:org")
  expect_equal(r$full_path, "/orgs/:org")
  expect_equal(r$params, "org")
})

test_that("Route is compiled from the full path, parent included", {
  r <- Route$new(path = "/teams/:team/info")$compile("/orgs/:org")

  expect_equal(r$full_path, "/orgs/:org/teams/:team/info")
  expect_equal(r$params, c("org", "team"))

  # a static path under a dynamic parent has the parent's parameters
  r <- Route$new(path = "/info")$compile("/orgs/:org")
  expect_equal(r$params, "org")
})

test_that("paths are matched literally", {
  app <- Ambiorix$new()
  app$get("/file.json", function(req, res) res$send("file"))

  expect_equal(serve(app, mockRequest(path = "/file.json"))$body, "file")
  expect_equal(serve(app, mockRequest(path = "/fileXjson"))$status, 404L)
})

test_that("a path written as a regular expression warns", {
  app <- Ambiorix$new()
  handler <- function(req, res) res$send("ok")

  expect_warning(app$get("/users/.+", handler), "regular expression")
  expect_warning(app$get("/file\\.json", handler), "regular expression")
  expect_warning(app$get("/[a-z]", handler), "regular expression")
  expect_no_warning(app$get("/.well-known/:file", handler))
})

test_that("params are percent-decoded", {
  app <- Ambiorix$new()
  app$get("/users/:name", function(req, res) res$send(req$params$name))

  expect_equal(serve(app, mockRequest(path = "/users/a%20b"))$body, "a b")
})

test_that("Route params are not duplicated on repeated compile calls", {
  r <- Route$new(path = "/users/:id")
  r$compile()
  r$compile()

  expect_equal(r$params, "id")
})

test_that("route middleware runs for its route only, in order", {
  app <- Ambiorix$new()
  steps <- character()
  step <- function(name) {
    force(name)
    function(req, res) {
      steps <<- c(steps, name)
    }
  }

  app$use(step("app"))
  app$param("id", function(req, res, value, name) {
    steps <<- c(steps, "param")
  })

  app$get(
    "/users/:id",
    function(req, res) {
      steps <<- c(steps, "handler")
      res$send("user")
    },
    middleware = list(step("first"), step("second"))
  )
  app$get("/open", function(req, res) res$send("open"))

  expect_equal(serve(app, mockRequest(path = "/users/1"))$body, "user")
  expect_equal(steps, c("app", "first", "second", "param", "handler"))

  steps <- character()
  expect_equal(serve(app, mockRequest(path = "/open"))$body, "open")
  expect_equal(steps, "app")
})

test_that("route middleware can answer the request", {
  app <- Ambiorix$new()
  reached <- FALSE

  app$get(
    "/admin",
    function(req, res) {
      reached <<- TRUE
      res$send("welcome")
    },
    middleware = function(req, res) {
      res$status <- 401L
      res$send("unauthorised")
    }
  )

  resp <- serve(app, mockRequest(path = "/admin"))

  expect_equal(resp$status, 401L)
  expect_equal(resp$body, "unauthorised")
  expect_false(reached)
})

test_that("route middleware must be a function of `req` and `res`, or a list of them", {
  app <- Ambiorix$new()
  handler <- function(req, res) res$send("ok")

  expect_error(app$get("/", handler, middleware = "nope"), "`middleware` must")
  expect_error(
    app$get("/", handler, middleware = function(req) NULL),
    "`middleware` must"
  )
  expect_error(
    app$get("/", handler, middleware = list(handler, 1L)),
    "`middleware` must"
  )
})
