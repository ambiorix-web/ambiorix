test_that("rlication", {
  library(ambiorix)

  expect_error(Router$new())

  r <- Router$new("/users")

  r$get("/", function(req, res) {
    res$send("home")
  })

  r$post("/", function(req, res) {
    res$send("home")
  })

  r$put("/", function(req, res) {
    res$send("home")
  })

  r$patch("/", function(req, res) {
    res$send("home")
  })

  r$delete("/", function(req, res) {
    res$send("home")
  })

  r$all("/", function(req, res) {
    res$send("home")
  })

  r$options("/", function(req, res) {
    res$send("home")
  })

  # dynamic
  r$get("/.path", function(req, res) {
    res$send("home")
  })

  r$receive("message", function(...) {
    print("received")
  })

  expect_type(r$get_routes(), "list")
  expect_length(r$get_routes(), 8L)
  expect_snapshot(r)

  app <- Ambiorix$new()
  app$use(r)
  expect_type(app$get_routes(), "list")
  expect_length(app$get_routes(), 8L)
})

test_that("a :token in a router's basepath is matched at any depth", {
  app <- Ambiorix$new()

  orgs <- Router$new("/orgs/:org")
  orgs$get("/info", function(req, res) {
    res$send(paste("org", req$params$org))
  })

  teams <- Router$new("/teams/:team")
  teams$get("/info", function(req, res) {
    res$send(paste("org", req$params$org, "team", req$params$team))
  })

  deep <- Router$new("/deep")
  deep$get("/info", function(req, res) {
    res$send(paste("deep", req$params$org, req$params$team))
  })

  teams$use(deep)
  orgs$use(teams)
  app$use(orgs)

  call <- function(path) {
    serve(app, mockRequest(path = path))$body
  }

  expect_equal(call("/orgs/acme/info"), "org acme")
  expect_equal(call("/orgs/acme/teams/core/info"), "org acme team core")
  expect_equal(call("/orgs/acme/teams/core/deep/info"), "deep acme core")

  # a token matches one segment, never an empty one
  expect_equal(call("/orgs/acme/x/info"), "404: Not found")
  expect_equal(call("/orgs//info"), "404: Not found")
})

test_that("an exact path on a router beats a token on its parent", {
  app <- Ambiorix$new()

  app$get("/users/:id", function(req, res) {
    res$send(paste("user", req$params$id))
  })

  me <- Router$new("/users")
  me$get("/me", function(req, res) {
    res$send("me")
  })
  app$use(me)

  expect_equal(serve(app, mockRequest(path = "/users/me"))$body, "me")
  expect_equal(
    serve(app, mockRequest(path = "/users/1"))$body,
    "user 1"
  )
})

test_that("a router's middleware runs for every route under its basepath", {
  app <- Ambiorix$new()
  tag <- function(label) {
    function(req, res) {
      req$trail <- c(req$trail, label)
    }
  }
  show <- function(req, res) res$send(paste(req$trail, collapse = " > "))

  a <- Router$new("/api")
  a$use(tag("a"))
  a$get("/private", show)

  # another router at the same path, and one below it: scoped by path, not
  # by router, so both run `a`'s middleware
  b <- Router$new("/api")
  b$get("/health", show)
  c <- Router$new("/api/public")
  c$get("/info", show)

  # a router at the root runs its middleware for every route
  d <- Router$new("")
  d$use(tag("d"))

  app$get("/app-route", show)
  app$use(a)
  app$use(b)
  app$use(c)
  app$use(d)

  call <- function(path) serve(app, mockRequest(path = path))$body

  expect_equal(call("/api/private"), "a > d")
  expect_equal(call("/api/health"), "a > d")
  expect_equal(call("/api/public/info"), "a > d")
  expect_equal(call("/app-route"), "d")
})

test_that("a basepath without a leading `/` is scoped like any other", {
  app <- Ambiorix$new()
  app$use(function(req, res) {
    req$trail <- c(req$trail, "app")
  })
  app$param("id", function(req, res, value, name) {
    req$trail <- c(req$trail, paste0("param:", value))
  })

  api <- Router$new("api")
  api$use(function(req, res) {
    req$trail <- c(req$trail, "api")
  })
  api$get("/secret/:id", function(req, res) {
    res$send(paste(req$trail, collapse = " > "))
  })
  app$use(api)

  # the app's middleware and param middleware run for the router's routes
  resp <- serve(app, mockRequest(path = "/api/secret/1"))
  expect_equal(resp$body, "app > api > param:1")
})

test_that("a route with fewer parameters is tried first", {
  app <- Ambiorix$new()

  # registered first, and no shorter as a pattern
  app$get("/:a/:b/:c", function(req, res) res$send("three"))
  app$get("/users/:id/posts", function(req, res) res$send("one"))
  app$get("/u/:id/:tab", function(req, res) res$send("two"))

  call <- function(path) {
    serve(app, mockRequest(path = path))$body
  }

  expect_equal(call("/users/1/posts"), "one")
  expect_equal(call("/u/1/settings"), "two")
  expect_equal(call("/x/y/z"), "three")
})

test_that("a router's middleware runs under a :token basepath", {
  app <- Ambiorix$new()
  app$use(function(req, res) {
    req$trail <- c(req$trail, "app")
  })

  orgs <- Router$new("/orgs/:org")
  orgs$use(function(req, res) {
    req$trail <- c(req$trail, "orgs")
  })

  teams <- Router$new("/teams/:team")
  teams$use(function(req, res) {
    req$trail <- c(req$trail, "teams")
  })
  teams$get("/info", function(req, res) {
    res$send(paste(req$trail, collapse = " > "))
  })

  # a sibling's middleware must not run, nor one whose basepath is only a
  # prefix of the text
  repos <- Router$new("/repos/:repo")
  repos$use(function(req, res) {
    req$trail <- c(req$trail, "repos")
  })
  orgsx <- Router$new("/orgs/:org-archive")
  orgsx$use(function(req, res) {
    req$trail <- c(req$trail, "orgsx")
  })
  orgsx$get("/info", function(req, res) {
    res$send(paste(req$trail, collapse = " > "))
  })

  orgs$use(teams)
  orgs$use(repos)
  app$use(orgs)
  app$use(orgsx)

  resp <- serve(app, mockRequest(path = "/orgs/acme/teams/core/info"))
  expect_equal(resp$body, "app > orgs > teams")
})

test_that("a router mounted in two places answers at both", {
  app <- Ambiorix$new()

  status <- Router$new("/status")
  status$get("/ping", function(req, res) {
    res$send("pong")
  })

  api <- Router$new("/api")
  api$use(status)
  app$use(api)
  app$use(status)

  expect_equal(
    serve(app, mockRequest(path = "/status/ping"))$body,
    "pong"
  )
  expect_equal(
    serve(app, mockRequest(path = "/api/status/ping"))$body,
    "pong"
  )

  # compiling does not touch the router's own routes
  own <- status$.__enclos_env__$private$.routes[[1]]
  expect_null(own$full_path)
})

test_that("a parameter middleware runs after the middleware, for mounted routers too", {
  app <- Ambiorix$new()

  # registered before the middleware, still runs after it
  app$param("org", function(req, res, value, name) {
    req$trail <- c(req$trail, paste("app", name, value))
  })
  app$use(function(req, res) {
    req$trail <- c(req$trail, "app mw")
  })

  orgs <- Router$new("/orgs/:org")
  orgs$param("org", function(req, res, value, name) {
    req$trail <- c(req$trail, paste("orgs", name, value))
  })
  orgs$use(function(req, res) {
    req$trail <- c(req$trail, "orgs mw")
  })
  orgs$get("/info", function(req, res) {
    res$send(paste(req$trail, collapse = " > "))
  })

  teams <- Router$new("/teams/:team")
  teams$param("team", function(req, res, value, name) {
    req$trail <- c(req$trail, paste("teams", name, value))
  })
  teams$get("/info", function(req, res) {
    res$send(paste(req$trail, collapse = " > "))
  })

  # a sibling's parameter middleware must not run, whatever its name
  other <- Router$new("/other")
  other$param("org", function(req, res, value, name) {
    req$trail <- c(req$trail, "other")
  })
  other$get("/:org", function(req, res) {
    res$send(paste(req$trail, collapse = " > "))
  })

  orgs$use(teams)
  app$use(orgs)
  app$use(other)

  call <- function(path) {
    serve(app, mockRequest(path = path))$body
  }

  expect_equal(
    call("/orgs/acme/info"),
    "app mw > orgs mw > app org acme > orgs org acme"
  )
  expect_equal(
    call("/orgs/acme/teams/core/info"),
    "app mw > orgs mw > app org acme > orgs org acme > teams team core"
  )
  expect_equal(call("/other/acme"), "app mw > app org acme > other")
})

test_that("a parameter middleware answers the request when it returns a response", {
  app <- Ambiorix$new()

  app$param("id", function(req, res, value, name) {
    if (value == "0") {
      res$status <- 403L
      return(res$send("forbidden"))
    }
  })
  app$get("/items/:id", function(req, res) {
    res$send(paste("item", req$params$id))
  })

  resp <- serve(app, mockRequest(path = "/items/0"))
  expect_equal(resp$status, 403L)
  expect_equal(resp$body, "forbidden")

  resp <- serve(app, mockRequest(path = "/items/1"))
  expect_equal(resp$body, "item 1")
})

test_that("a parameter middleware receives the validated value", {
  app <- Ambiorix$new()

  seen <- NULL
  app$param("id", function(req, res, value, name) {
    seen <<- value
  })
  app$get(
    "/items/:id",
    function(req, res) {
      res$send("ok")
    },
    docs = openapi_docs(
      validate = TRUE,
      parameters = openapi_param(
        name = "id",
        location = "path",
        schema = openapi_schema_integer()
      )
    )
  )

  resp <- serve(app, mockRequest(path = "/items/42"))
  expect_equal(resp$body, "ok")
  expect_identical(seen, 42L)

  # an invalid value is answered before the parameter middleware runs
  seen <- NULL
  resp <- serve(app, mockRequest(path = "/items/abc"))
  expect_equal(resp$status, 400L)
  expect_null(seen)
})

test_that("an app prints as a tree of its routers, routes and middleware", {
  auth <- function(req, res) NULL
  limit <- function(req, res) NULL
  handler <- function(req, res) res$send("ok")

  posts <- Router$new("/posts")
  posts$delete("/:post", handler, middleware = list(auth, limit))

  users <- Router$new("/users")
  users$use(auth)
  users$param("id", function(req, res, value, name) NULL)
  users$get("/:id", handler, docs = openapi_docs(summary = "Get a user"))
  users$post(
    "/",
    handler,
    middleware = limit,
    error = function(req, res, error) NULL
  )
  users$use(posts)

  app <- Ambiorix$new()
  app$use(list(limit, auth))
  app$all("/", handler)
  app$static("assets", "static")
  app$receive("hello", function(msg, ws) NULL)
  app$use(users)
  app$use(Router$new("/empty"))

  expect_snapshot(app)
  expect_snapshot(users)

  # a router on its own knows nothing of where it is mounted
  expect_snapshot(posts)
})

test_that("a static path prints with one leading slash, however it was given", {
  app <- Ambiorix$new()
  app$static("public", "/")
  app$static("assets", "/static")
  app$static("www", "files")

  lines <- cli::ansi_strip(app$format())
  expect_match(lines[[2]], "static   /  ", fixed = TRUE)
  expect_match(lines[[3]], "static   /static  ", fixed = TRUE)
  expect_match(lines[[4]], "static   /files  ", fixed = TRUE)
})

test_that("a middleware is labelled by the expression it was registered with", {
  auth <- function(req, res) NULL
  mws <- list(auth, auth)
  cors <- function(origin) function(req, res) NULL

  app <- Ambiorix$new()
  app$use(auth)
  app$use(cors("*"))
  app$use(mws)
  app$use(function(req, res) NULL)

  labels <- vapply(
    app$get_middleware(),
    function(fn) cli::ansi_strip(format(fn)),
    character(1)
  )
  expect_equal(labels[1:4], c("auth", "cors(\"*\")", "mws[[1]]", "mws[[2]]"))
  expect_match(labels[[5]], "^<anonymous>")

  # followed by where it was written, when R kept the source reference
  fn <- eval(parse(text = "function(req, res) NULL", keep.source = TRUE))
  expect_equal(
    cli::ansi_strip(format(as_middleware(fn))),
    "<anonymous> <text>:1"
  )

  # still the function it was
  expect_true(is.function(app$get_middleware()[[1]]))
})
