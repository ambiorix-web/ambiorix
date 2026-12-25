#' Mirror What start() Does
#'
#' @param app Ambiorix app instance /// Required.
#'
#' @return `NULL` (invisibly).
#'
#' @keywords internal
#' @noRd
prepare_app <- function(app) {
  private <- app$.__enclos_env__$private

  private$.compile()
  invisible(NULL)
}

#' Process Mock Request
#'
#' @param app Ambiorix app instance /// Required.
#'
#' @param path String /// Optional.
#'             Route path. Defaults to "/".
#'
#' @param query String /// Optional.
#'              Query string. Defaults to "".
#'
#' @return [Response()]
#'
#' @keywords internal
#' @noRd
call_app <- function(app, path = "/", query = "") {
  req <- mockRequest(path = path, query = query)$body
  app$.__enclos_env__$private$.call(req)
}

test_that("default global error handler returns 500 on route error", {
  app <- Ambiorix$new()

  app$get("/", function(req, res) {
    stop("boom")
  })

  prepare_app(app)
  resp <- call_app(app)

  expect_equal(resp$status, 500L)

  stop_all()
})

test_that("global error handler set before routes is used on error", {
  app <- Ambiorix$new()

  app$error <- function(req, res, error) {
    res$status <- 503L
    res$send("custom before")
  }

  app$get("/", function(req, res) {
    stop("boom")
  })

  prepare_app(app)
  resp <- call_app(app)

  expect_equal(resp$status, 503L)
  expect_equal(resp$body, "custom before")

  stop_all()
})

test_that("global error handler set after routes is used on error", {
  app <- Ambiorix$new()

  app$get("/", function(req, res) {
    stop("boom")
  })

  app$error <- function(req, res, error) {
    res$status <- 503L
    res$send("custom after")
  }

  prepare_app(app)
  resp <- call_app(app)

  expect_equal(resp$status, 503L)
  expect_equal(resp$body, "custom after")

  stop_all()
})

test_that("route-specific error handler takes priority over global handler", {
  app <- Ambiorix$new()

  app$error <- function(req, res, error) {
    res$status <- 500L
    res$send("global handler")
  }

  app$get(
    "/",
    function(req, res) {
      stop("boom")
    },
    error = function(req, res, error) {
      res$status <- 422L
      res$send("route handler")
    }
  )

  prepare_app(app)
  resp <- call_app(app)

  expect_equal(resp$status, 422L)
  expect_equal(resp$body, "route handler")

  stop_all()
})

test_that("route-specific handler does not bleed into other routes", {
  app <- Ambiorix$new()

  app$error <- function(req, res, error) {
    res$status <- 500L
    res$send("global handler")
  }

  app$get(
    "/specific",
    function(req, res) {
      stop("boom")
    },
    error = function(req, res, error) {
      res$status <- 422L
      res$send("route handler")
    }
  )

  app$get("/other", function(req, res) {
    stop("boom")
  })

  prepare_app(app)

  resp_specific <- call_app(app, "/specific")
  resp_other <- call_app(app, "/other")

  expect_equal(resp_specific$status, 422L)
  expect_equal(resp_specific$body, "route handler")

  expect_equal(resp_other$status, 500L)
  expect_equal(resp_other$body, "global handler")

  stop_all()
})

test_that("a router's error handler answers its routes, in any order", {
  app <- Ambiorix$new()

  app$error <- function(req, res, error) {
    res$status <- 500L
    res$send("app handler")
  }

  router <- Router$new("/api")

  router$get("/boom", function(req, res) {
    stop("boom")
  })

  # set after the route, like the app's
  router$set_error(function(req, res, error) {
    res$status <- 503L
    res$send("router handler")
  })

  app$use(router)

  app$get("/boom", function(req, res) {
    stop("boom")
  })

  prepare_app(app)

  resp <- call_app(app, "/api/boom")
  expect_equal(resp$status, 503L)
  expect_equal(resp$body, "router handler")

  # does not bleed into the app's own routes
  resp <- call_app(app, "/boom")
  expect_equal(resp$status, 500L)
  expect_equal(resp$body, "app handler")

  expect_error(router$set_error("not a function"))

  stop_all()
})

test_that("error handlers resolve route, then router, then parent, then app", {
  app <- Ambiorix$new()

  app$error <- function(req, res, error) {
    res$send("app handler")
  }

  outer <- Router$new("/outer")
  outer$error <- function(req, res, error) {
    res$send("outer handler")
  }

  inner <- Router$new("/inner")
  inner$error <- function(req, res, error) {
    res$send("inner handler")
  }

  bare <- Router$new("/bare")

  inner$get(
    "/route",
    function(req, res) stop("boom"),
    error = function(req, res, error) {
      res$send("route handler")
    }
  )
  inner$get("/router", function(req, res) stop("boom"))
  bare$get("/parent", function(req, res) stop("boom"))
  outer$get("/self", function(req, res) stop("boom"))

  outer$use(inner)
  outer$use(bare)
  app$use(outer)

  # a sibling router mounted beside `outer` must not take its handler
  beside <- Router$new("/beside")
  beside$get("/app", function(req, res) stop("boom"))
  app$use(beside)

  prepare_app(app)

  expect_equal(call_app(app, "/outer/inner/route")$body, "route handler")
  expect_equal(call_app(app, "/outer/inner/router")$body, "inner handler")
  expect_equal(call_app(app, "/outer/bare/parent")$body, "outer handler")
  expect_equal(call_app(app, "/outer/self")$body, "outer handler")
  expect_equal(call_app(app, "/beside/app")$body, "app handler")

  stop_all()
})

test_that("error handler receives the actual error condition", {
  app <- Ambiorix$new()

  captured_error <- NULL
  app$error <- function(req, res, error) {
    captured_error <<- error
    res$status <- 500L
    res$send("error caught")
  }

  app$get("/", function(req, res) {
    stop("specific message")
  })

  prepare_app(app)
  call_app(app)

  expect_true(inherits(captured_error, "error"))
  expect_equal(conditionMessage(captured_error), "specific message")

  stop_all()
})

test_that("an error in a middleware is answered by the error handler", {
  app <- Ambiorix$new()

  captured_error <- NULL
  app$error <- function(req, res, error) {
    captured_error <<- error
    res$status <- 503L
    res$send("global handler")
  }

  app$use(function(req, res) {
    stop("middleware bug")
  })

  app$get("/", function(req, res) {
    res$send("never reached")
  })

  prepare_app(app)
  resp <- call_app(app)

  expect_equal(resp$status, 503L)
  expect_equal(resp$body, "global handler")
  expect_equal(conditionMessage(captured_error), "middleware bug")

  stop_all()
})

test_that("an error in a parameter middleware is answered by the error handler", {
  app <- Ambiorix$new()

  app$error <- function(req, res, error) {
    res$status <- 503L
    res$send(conditionMessage(error))
  }

  app$param("id", function(req, res, value, name) {
    stop("param middleware bug")
  })

  app$get("/items/:id", function(req, res) {
    res$send("never reached")
  })

  prepare_app(app)
  resp <- call_app(app, "/items/1")

  expect_equal(resp$status, 503L)
  expect_equal(resp$body, "param middleware bug")

  stop_all()
})

test_that("an error in `on_invalid` is answered by the error handler", {
  app <- Ambiorix$new()

  app$error <- function(req, res, error) {
    res$status <- 503L
    res$send(conditionMessage(error))
  }

  app$openapi(
    on_invalid = function(req, res, details) {
      stop("on_invalid bug")
    }
  )

  app$get(
    "/items",
    function(req, res) {
      res$send("never reached")
    },
    docs = openapi_docs(
      parameters = openapi_param(
        name = "n",
        schema = openapi_schema_integer()
      )
    )
  )

  prepare_app(app)

  # a valid request never meets `on_invalid`
  resp <- call_app(app, "/items", query = "?n=1")
  expect_equal(resp$body, "never reached")

  resp <- call_app(app, "/items", query = "?n=abc")
  expect_equal(resp$status, 503L)
  expect_equal(resp$body, "on_invalid bug")

  stop_all()
})

test_that("a route's own error handler answers for its middleware too", {
  app <- Ambiorix$new()

  app$error <- function(req, res, error) {
    res$status <- 500L
    res$send("global handler")
  }

  app$use(function(req, res) {
    stop("middleware bug")
  })

  app$get(
    "/",
    function(req, res) {
      res$send("never reached")
    },
    error = function(req, res, error) {
      res$status <- 422L
      res$send("route handler")
    }
  )

  prepare_app(app)
  resp <- call_app(app)

  expect_equal(resp$status, 422L)
  expect_equal(resp$body, "route handler")

  stop_all()
})

test_that("a stage that answers early still does, and forward() still forwards", {
  app <- Ambiorix$new()

  app$use(function(req, res) {
    if (identical(req$query$auth, "no")) {
      res$status <- 401L
      return(res$send("middleware answered"))
    }
  })

  app$get("/", function(req, res) {
    forward()
  })

  app$get("/", function(req, res) {
    res$send("second handler")
  })

  prepare_app(app)

  resp <- call_app(app, query = "?auth=no")
  expect_equal(resp$status, 401L)
  expect_equal(resp$body, "middleware answered")

  resp <- call_app(app)
  expect_equal(resp$body, "second handler")

  stop_all()
})

test_that("a handler that is not a function is refused with the handler's message", {
  app <- Ambiorix$new()

  expect_error(app$get("/", "notfn"), "`handler` must be a function")
  expect_error(app$set_404("notfn"), "`handler` must be a function")
  expect_error(app$set_error("notfn"), "`handler` must be a function")
  expect_error(app$param("id", "notfn"), "`handler` must be a function")
  expect_error(
    app$get("/", function(req, res) NULL, middleware = list("notfn")),
    "`middleware` must be a function"
  )
})

test_that("a route's error handler is checked when the route is registered", {
  app <- Ambiorix$new()
  handler <- function(req, res) {
    res$send("ok")
  }

  expect_error(
    app$get("/", handler, error = "notfn"),
    "`error` must be a function"
  )
  expect_error(
    app$post("/", handler, error = function(req, res) NULL),
    "`error` must be a function"
  )
  expect_length(app$get_routes(), 0L)

  expect_no_error(app$get("/", handler, error = function(req, res, error) NULL))
  expect_no_error(app$get("/x", handler))
})

test_that("the `error` field only takes an error handler", {
  handler <- function(req, res, error) {
    res$send("handled")
  }

  app <- Ambiorix$new()
  default <- app$error
  expect_error(app$error <- "notfn", "`error` must be a function")
  expect_error(
    app$error <- function(req, res) NULL,
    "`error` must be a function"
  )
  expect_error(app$error <- NULL, "`error` must be a function")
  expect_identical(app$error, default)

  app$error <- handler
  expect_identical(app$error, handler)

  router <- Router$new("/users")
  expect_null(router$error)
  expect_error(router$error <- "notfn", "`error` must be a function")

  router$set_error(handler)
  expect_identical(router$error, handler)

  router$error <- NULL
  expect_null(router$error)
})
