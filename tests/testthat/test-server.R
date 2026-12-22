test_that("static files are served without their uri", {
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  writeLines("body {}", file.path(dir, "app.css"))

  app <- Ambiorix$new()
  app$static(dir, "assets")

  resp <- serve(app, mockRequest(path = "/assets/app.css"))
  expect_equal(resp$status, 200L)
  expect_equal(resp$body, "body {}\n")
  expect_equal(serve(app, mockRequest(path = "/assets/no.css"))$status, 404L)
})

test_that("each method reaches its route", {
  app <- Ambiorix$new()
  show <- function(req, res) res$send(req$REQUEST_METHOD)
  app$post("/one", show)
  app$options("/one", show)
  app$all("/any", show)

  send <- function(method, path) {
    serve(app, mockRequest(method = method, path = path))
  }

  expect_equal(send("POST", "/one")$body, "POST")
  expect_equal(send("OPTIONS", "/one")$body, "OPTIONS")
  expect_equal(send("GET", "/one")$status, 404L)
  for (method in c("GET", "POST", "PUT", "DELETE", "PATCH")) {
    expect_equal(send(method, "/any")$body, method)
  }
})

test_that("a request carries its query, headers, cookies and body", {
  app <- Ambiorix$new()
  app$post("/", function(req, res) {
    res$json(list(
      q = req$query$q,
      raw = req$QUERY_STRING,
      token = req$get_header("x-token"),
      cookie = req$cookie$a,
      name = req$parse_json()$name,
      path = req$PATH_INFO
    ))
  })

  resp <- serve(
    app,
    mockRequest(
      method = "POST",
      query = "?q=a%20b",
      cookie = "a=1; b=2",
      headers = c("x-token" = "t", "content-type" = "application/json"),
      body = '{"name":"Ada"}'
    )
  )
  expect_equal(
    yyjsonr::read_json_str(resp$body),
    list(
      q = "a b",
      raw = "?q=a%20b",
      token = "t",
      cookie = "1",
      name = "Ada",
      path = "/"
    )
  )
})

test_that("a request carries the address of its client", {
  app <- Ambiorix$new()
  app$get("/", function(req, res) {
    res$send(paste(req$REMOTE_ADDR, req$REMOTE_PORT))
  })

  expect_match(serve(app)$body, "^127\\.0\\.0\\.1 [0-9]+$")
})

test_that("a malformed query string is a 400", {
  app <- Ambiorix$new()
  app$get("/", function(req, res) res$send("ok"))
  expect_equal(serve(app, mockRequest()$body)$status, 200L)

  req <- mongoose::Request(method = "GET", path = "/", query = "q=%zz")
  expect_equal(serve(app, req)$status, 400L)
})

test_that("responses keep their headers, repeated ones and raw bodies", {
  app <- Ambiorix$new()
  bytes <- as.raw(c(0, 1, 255))
  app$get("/", function(req, res) {
    res$cookie("a", "1")
    res$cookie("b", "2")
    res$send("ok")
  })
  app$get("/raw", function(req, res) {
    response(bytes, headers = list("Content-Length" = 99L))
  })
  app$get("/null", function(req, res) response(NULL, status = 204L))
  app$get("/not-a-response", function(req, res) 1L)

  headers <- serve(app)$headers
  expect_equal(sum(tolower(names(headers)) == "set-cookie"), 2L)

  resp <- serve(app, mockRequest(path = "/null"))
  expect_equal(resp$status, 204L)
  expect_equal(serve(app, mockRequest(path = "/not-a-response"))$status, 206L)

  expect_equal(as_mongoose_response(response(bytes))@body, bytes)
  expect_equal(as_mongoose_response(response(1L))@body, "1")
  expect_equal(as_mongoose_response(response(c("a", "b")))@body, "a\nb")
})

test_that("a body over the limit is refused, unless the limit is off", {
  app <- Ambiorix$new()
  app$post("/", function(req, res) {
    res$send(as.character(length(req$body@body)))
  })
  big <- mockRequest(method = "POST", body = raw(2000))

  app$limit <- 1000L
  expect_equal(serve(app, big)$status, 413L)

  app$limit <- 0L
  expect_equal(serve(app, big)$body, "2000")
})

test_that("the 404 handler, on_stop, and a failing error handler", {
  app <- Ambiorix$new()
  stopped <- 0L
  app$on_stop <- function() stopped <<- stopped + 1L
  app$set_404(function(req, res) {
    res$status <- 404L
    res$send(paste("no", req$PATH_INFO))
  })
  app$get("/boom", function(req, res) stop("boom"))
  app$error <- function(req, res, error) stop("worse")

  resp <- serve(app, mockRequest(path = "/x"))
  expect_equal(resp$status, 404L)
  expect_equal(resp$body, "no /x")
  expect_equal(stopped, 1L)

  expect_equal(serve(app, mockRequest(path = "/boom"))$status, 500L)
  # the app can be started again
  expect_equal(stopped, 2L)
})

test_that("a multipart file keeps its documented shape", {
  app <- Ambiorix$new()
  form <- NULL
  app$post("/", function(req, res) {
    form <<- req$parse_multipart()
    res$send("ok")
  })

  body <- paste(
    "--b",
    "Content-Disposition: form-data; name=\"doc\"; filename=\"a.csv\"",
    "Content-Type: text/csv",
    "",
    "x,y",
    "--b--",
    "",
    sep = "\r\n"
  )
  serve(
    app,
    mockRequest(
      method = "POST",
      headers = c("content-type" = "multipart/form-data; boundary=b"),
      body = body
    )
  )

  expect_equal(form$doc$filename, "a.csv")
  expect_equal(form$doc$content_type, "text/csv")
  expect_equal(rawToChar(form$doc$value), "x,y")
})

test_that("websockets receive, reply and leave", {
  skip_if_not_installed("websocket")

  app <- Ambiorix$new()
  clients <- NULL
  app$get("/", function(req, res) res$send("home"))
  app$receive("hello", function(msg, ws) {
    clients <<- length(get_websocket_clients())
    ws$send("hello", paste(msg, "back"))
  })

  reply <- NULL
  gone <- FALSE
  ws <- NULL
  with_server(app, function(port) {
    if (is.null(ws)) {
      ws <<- websocket::WebSocket$new(sprintf("ws://127.0.0.1:%s/ws", port))
      ws$onOpen(function(event) {
        ws$send('{"isAmbiorix":true,"name":"hello","message":"hi"}')
      })
      ws$onMessage(function(event) {
        reply <<- event$data
        ws$close()
      })
    }
    gone <<- !is.null(reply) && !length(get_websocket_clients())
    gone
  })

  expect_equal(yyjsonr::read_json_str(reply)$message, "hi back")
  expect_equal(clients, 1L)
  expect_true(gone)
})

test_that("a custom websocket handler gets every message", {
  skip_if_not_installed("websocket")

  app <- Ambiorix$new()
  app$get("/", function(req, res) res$send("home"))
  got <- NULL
  reply <- NULL
  app$websocket <- function(ws, message) {
    got <<- message
    mongoose::send(ws, "heard")
  }

  ws <- NULL
  with_server(app, function(port) {
    if (is.null(ws)) {
      ws <<- websocket::WebSocket$new(sprintf("ws://127.0.0.1:%s/ws", port))
      ws$onOpen(function(event) ws$send("raw text"))
      ws$onMessage(function(event) reply <<- event$data)
    }
    !is.null(reply)
  })

  expect_equal(got, "raw text")
  expect_equal(reply, "heard")
})

test_that("a websocket handler that takes no message is refused", {
  app <- Ambiorix$new()
  expect_error(app$websocket <- function(ws) NULL, "`ws` and `message`")
})

test_that("a cookie comes back with the value it was set to", {
  value <- "a%20b; Domain=evil.com, +=\u00e9"
  app <- Ambiorix$new()
  app$get("/", function(req, res) {
    res$cookie("a", value)
    res$send("ok")
  })
  sent <- serve(app)$headers[["set-cookie"]]
  expect_no_match(sent, "Domain=evil", fixed = TRUE)

  pair <- sub(";.*$", "", sent)
  expect_equal(mockRequest(cookie = pair)$cookie$a, value)
})

test_that("an error handler that fails, or an unreadable request, is a 500", {
  app <- Ambiorix$new()
  app$get("/", function(req, res) stop("first"))
  app$error <- function(req, res, error) stop("second")
  expect_equal(serve(app)$status, 500L)

  .globals$cookieParser <- function(req) stop("no cookies")
  on.exit(.globals$cookieParser <- default_cookie_parser)
  # built from `mongoose::Request`: `mockRequest()` runs the parser too
  req <- mongoose::Request(method = "GET", path = "/", query = "")
  expect_equal(serve(app, req)$status, 500L)
})

test_that("stop() and stop_all() are deprecated", {
  expect_warning(Ambiorix$new()$stop(), "deprecated")
  expect_warning(stop_all(), "deprecated")
})
