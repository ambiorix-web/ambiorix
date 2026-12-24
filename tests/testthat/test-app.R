test_that("application", {
  library(ambiorix)

  app <- Ambiorix$new()

  app$get("/", function(req, res) {
    res$send("home")
  })

  app$post("/", function(req, res) {
    res$send("home")
  })

  app$put("/", function(req, res) {
    res$send("home")
  })

  app$patch("/", function(req, res) {
    res$send("home")
  })

  app$delete("/", function(req, res) {
    res$send("home")
  })

  app$all("/", function(req, res) {
    res$send("home")
  })

  app$options("/", function(req, res) {
    res$send("home")
  })

  # dynamic
  app$get("/.path", function(req, res) {
    res$send("home")
  })

  app$receive("message", function(...) {
    print("received")
  })

  expect_type(app$get_routes(), "list")
  expect_length(app$get_routes(), 8L)
  expect_snapshot(app)

  stop_all()
})

test_that("app$openapi enables docs and returns self", {
  app <- Ambiorix$new()

  out <- app$openapi(title = "My API", version = "2.0.0")
  expect_identical(out, app)

  expect_error(app$openapi(title = 1L))
  expect_error(app$openapi(version = 1L))

  stop_all()
})

test_that("app$openapi lets `info` override title, version and description", {
  stored <- function(...) {
    app <- Ambiorix$new()
    app$openapi(...)
    environment(app$openapi)$private$.openapi_info
  }

  expect_equal(stored(), list(title = "API", version = "1.0.0"))

  expect_equal(
    stored(title = "Mine", version = "2.0.0", description = "About"),
    list(title = "Mine", version = "2.0.0", description = "About")
  )

  info <- list(title = "Theirs", version = "3.0.0", description = "Other")
  expect_equal(
    stored(
      title = "Mine",
      version = "2.0.0",
      description = "About",
      info = info
    ),
    info
  )

  stop_all()
})

test_that("openapi docs routes are registered on start", {
  app <- Ambiorix$new()
  app$openapi(title = "My API", version = "1.0.0")

  app$get(
    "/users/:id",
    function(req, res) res$json(list(id = req$params$id)),
    docs = openapi_docs(summary = "Get a user")
  )

  # emulate what `start()` does before launching the server
  private <- environment(app$openapi)$private
  private$.register_openapi_routes()
  private$.compile()

  paths <- vapply(
    X = private$.compiled$routes,
    FUN = function(route) {
      route$path
    },
    FUN.VALUE = character(1)
  )

  expect_true("/openapi.json" %in% paths)
  expect_true("/docs" %in% paths)

  stop_all()
})

test_that("openapi docs routes are not shadowed by dynamic routes", {
  app <- Ambiorix$new()
  app$openapi(title = "My API", version = "1.0.0")

  app$get(
    "/:page",
    function(req, res) res$send("page"),
    docs = openapi_docs(summary = "A page")
  )

  private <- environment(app$openapi)$private
  private$.register_openapi_routes()
  private$.compile()

  # the first route matching /docs & /openapi.json must be the
  # docs routes themselves, not the dynamic /:page route
  first_match <- function(path) {
    for (route in private$.compiled$routes) {
      if (grepl(route$pattern, path)) {
        return(route$full_path)
      }
    }
    NULL
  }

  expect_equal(first_match("/docs"), "/docs")
  expect_equal(first_match("/openapi.json"), "/openapi.json")

  stop_all()
})

test_that("openapi routes are registered only once", {
  app <- Ambiorix$new()
  app$openapi(title = "My API", version = "1.0.0")

  app$get(
    "/",
    function(req, res) res$send("home"),
    docs = openapi_docs(summary = "Home")
  )

  private <- environment(app$openapi)$private
  private$.register_openapi_routes()
  private$.register_openapi_routes()
  private$.compile()

  paths <- vapply(
    X = private$.compiled$routes,
    FUN = function(route) {
      route$path
    },
    FUN.VALUE = character(1)
  )

  expect_equal(sum(paths == "/docs"), 1L)
  expect_equal(sum(paths == "/openapi.json"), 1L)

  stop_all()
})

test_that("openapi registration serves the swagger ui assets locally", {
  app <- Ambiorix$new()
  app$openapi(title = "My API", version = "1.0.0")

  app$get(
    "/",
    function(req, res) res$send("home"),
    docs = openapi_docs(summary = "Home")
  )

  private <- environment(app$openapi)$private
  private$.register_openapi_routes()

  expect_true("__swagger__" %in% names(private$.static))
  expect_equal(
    private$.static[["__swagger__"]],
    system.file("swagger-ui", package = "ambiorix")
  )

  stop_all()
})

test_that("openapi assets path is configurable", {
  app <- Ambiorix$new()
  app$openapi(
    title = "My API",
    version = "1.0.0",
    assets_path = "/swagger-assets"
  )

  app$get(
    "/",
    function(req, res) res$send("home"),
    docs = openapi_docs(summary = "Home")
  )

  private <- environment(app$openapi)$private
  private$.register_openapi_routes()

  expect_true("swagger-assets" %in% names(private$.static))
  expect_false("__swagger__" %in% names(private$.static))

  expect_error(app$openapi(assets_path = 1L))

  stop_all()
})

test_that("openapi assets are skipped when they collide with static dirs", {
  app <- Ambiorix$new()
  app$openapi(title = "My API", version = "1.0.0")

  app$static(tempdir(), "__swagger__")

  private <- environment(app$openapi)$private
  events <- logged(private$.register_openapi_routes())
  expect_length(events, 1L)
  expect_identical(events[[1L]]$level, "WARN")
  expect_match(events[[1L]]$msg, "already registered")
  expect_identical(events[[1L]]$fields$path, "/__swagger__")

  # the user-defined static directory was left untouched
  expect_equal(sum(names(private$.static) == "__swagger__"), 1L)
  expect_equal(private$.static[["__swagger__"]], tempdir())

  stop_all()
})

test_that("openapi routes are skipped when they collide with user routes", {
  app <- Ambiorix$new()
  app$openapi(title = "My API", version = "1.0.0")

  app$get("/docs", function(req, res) res$send("my own docs"))

  private <- environment(app$openapi)$private
  events <- logged(private$.register_openapi_routes())
  expect_length(events, 1L)
  expect_identical(events[[1L]]$level, "WARN")
  expect_match(events[[1L]]$msg, "already registered")
  expect_identical(events[[1L]]$fields$path, "/docs")

  private$.compile()

  paths <- vapply(
    X = private$.compiled$routes,
    FUN = function(route) {
      route$path
    },
    FUN.VALUE = character(1)
  )

  # the colliding UI route was skipped, the spec route registered
  expect_equal(sum(paths == "/docs"), 1L)
  expect_equal(sum(paths == "/openapi.json"), 1L)

  stop_all()
})

test_that("a second start() compiles the same tree", {
  app <- Ambiorix$new()
  app$openapi()
  app$get("/", function(req, res) res$send("home"))
  app$use(function(req, res) NULL)

  api <- Router$new("/api")
  api$get(
    "/x",
    function(req, res) res$send("x"),
    docs = openapi_docs(operation_id = "getX")
  )
  api$use(function(req, res) NULL)
  api$receive("ping", function(msg, ws) NULL)
  app$use(api)

  # emulate what `start()` does before launching the server, twice
  private <- environment(app$openapi)$private
  once <- function() {
    private$.register_openapi_routes()
    private$.compile()
    private$.build_openapi()
    private$.compiled
  }
  first <- once()
  second <- once()

  expect_length(second$routes, length(first$routes))
  expect_length(second$middleware, 2L)
  expect_length(second$receivers, 1L)

  paths <- vapply(
    X = second$routes,
    FUN = function(route) route$full_path,
    FUN.VALUE = character(1)
  )
  expect_true("/api/x" %in% paths)
  expect_false("/x" %in% paths)
})
