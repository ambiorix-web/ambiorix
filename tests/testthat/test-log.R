test_that("an event carries its level, message and fields", {
  events <- logged(out <- log_info("hello", user = 2L, tags = c("a", "b")))

  expect_identical(events, list(out))
  expect_s3_class(out$time, "POSIXct")
  expect_identical(
    out[-1L],
    list(
      level = "INFO",
      msg = "hello",
      fields = list(user = 2L, tags = c("a", "b"))
    )
  )

  expect_error(log_info("hello", 2L), "must be named")
  expect_error(log_info("hello", id = 1L, id = 2L), "Duplicate field names")
  expect_error(log_info(), "Missing msg")
  expect_error(log_info(1L), "must be a string")
  expect_error(log_info(NA_character_), "must be a string")

  # field names that match `log_event()` parameters do not collide
  events <- logged(
    out <- log_info("Query done", time = 0.5, level = "L2", fields = 1L)
  )
  expect_identical(out$level, "INFO")
  expect_identical(
    out$fields,
    list(time = 0.5, level = "L2", fields = 1L)
  )
})

test_that("events below the level are not logged", {
  events <- logged({
    expect_null(log_debug("hidden"))
    log_info("shown")
  })
  expect_identical(vapply(events, `[[`, "", "msg"), "shown")

  events <- logged(
    {
      log_warn("hidden")
      log_error("shown")
    },
    ambiorix.log.level = "ERROR"
  )
  expect_identical(vapply(events, `[[`, "", "level"), "ERROR")

  expect_error(
    logged(log_info("hello"), ambiorix.log.level = "LOUD"),
    "ambiorix.log.level"
  )
  expect_error(
    logged(log_info("hello"), ambiorix.log.level = c("INFO", "ERROR")),
    "ambiorix.log.level"
  )
  expect_error(
    logged(log_info("hello"), ambiorix.log.level = character()),
    "ambiorix.log.level"
  )
})

test_that("nothing is logged when `ambiorix.log.level` is `OFF`", {
  events <- logged(
    expect_null(log_error("hidden")),
    ambiorix.log.level = "OFF"
  )
  expect_length(events, 0L)
})

test_that("an event is formatted for people and for machines", {
  old <- options(cli.num_colors = 1L)
  on.exit(options(old))

  event <- list(
    time = as.POSIXct("2025-01-03 13:53:58.125", tz = "Africa/Nairobi"),
    level = "WARN",
    msg = "request",
    fields = list(
      path = "/members/1",
      status = 404L,
      note = "not here",
      time = 42L,
      level = "L2"
    )
  )

  expect_identical(
    format_log(event, "pretty"),
    paste(
      "2025-01-03 13:53:58.125+03:00 WARN  request",
      "path=/members/1 status=404 note=\"not here\" time=42 level=L2"
    )
  )
  expect_identical(
    format_log(event, "json"),
    paste0(
      "{\"time\":\"2025-01-03T13:53:58.125+03:00\",\"level\":\"WARN\",",
      "\"msg\":\"request\",\"fields\":{\"path\":\"/members/1\",\"status\":404,",
      "\"note\":\"not here\",\"time\":42,\"level\":\"L2\"}}"
    )
  )

  bare <- list(
    time = as.POSIXct("2025-01-03 13:53:58", tz = "Africa/Nairobi"),
    level = "INFO",
    msg = "hello",
    fields = list()
  )
  expect_identical(
    format_log(bare, "json"),
    "{\"time\":\"2025-01-03T13:53:58.000+03:00\",\"level\":\"INFO\",\"msg\":\"hello\"}"
  )

  old_format <- options(ambiorix.log.format = "json")
  on.exit(options(old_format), add = TRUE)
  expect_output(log_info("hello"), "\"msg\":\"hello\"", fixed = TRUE)
})

test_that("`format_log()` handles newlines, `NULL` fields and negative offsets", {
  old <- options(cli.num_colors = 1L)
  on.exit(options(old))

  event <- list(
    time = as.POSIXct("2025-01-03 13:53:58", tz = "Etc/GMT+5"),
    level = "ERROR",
    msg = "line1\nline2\r\nline3",
    fields = list(missing = NULL, empty = "")
  )

  expect_identical(
    format_log(event, "pretty"),
    paste(
      "2025-01-03 13:53:58.000-05:00 ERROR line1\\nline2\\r\\nline3",
      "missing=null empty=\"\""
    )
  )
  expect_identical(
    format_log(event, "json"),
    paste0(
      "{\"time\":\"2025-01-03T13:53:58.000-05:00\",\"level\":\"ERROR\",",
      "\"msg\":\"line1\\nline2\\r\\nline3\",",
      "\"fields\":{\"missing\":null,\"empty\":\"\"}}"
    )
  )
})

test_that("`format_log()` sanitises non-atomic and non-coercible field values", {
  old <- options(cli.num_colors = 1L)
  on.exit(options(old))

  env <- new.env(parent = emptyenv())
  app <- Ambiorix$new()
  err <- simpleError("boom", call = quote(f(1)))
  event <- list(
    time = as.POSIXct("2025-01-03 13:53:58", tz = "Africa/Nairobi"),
    level = "ERROR",
    msg = "failed",
    fields = list(
      err = err,
      fn = function() 1,
      env = env,
      app = app,
      meta = list(id = 1L, fn = function() 2),
      z = 1 + 2i
    )
  )

  expect_identical(
    format_log(event, "pretty"),
    paste(
      "2025-01-03 13:53:58.000+03:00 ERROR failed",
      "err=boom fn=<function> env=<environment> app=<Ambiorix>",
      "meta={\"id\":1,\"fn\":\"<function>\"} z=1+2i"
    )
  )
  expect_identical(
    format_log(event, "json"),
    paste0(
      "{\"time\":\"2025-01-03T13:53:58.000+03:00\",\"level\":\"ERROR\",",
      "\"msg\":\"failed\",\"fields\":{\"err\":\"boom\",",
      "\"fn\":\"<function>\",\"env\":\"<environment>\",",
      "\"app\":\"<Ambiorix>\",\"meta\":{\"id\":1,\"fn\":\"<function>\"},",
      "\"z\":\"1+2i\"}}"
    )
  )
  # raw objects on `event$fields` are preserved for custom sinks
  expect_identical(event$fields$err, err)
  expect_identical(event$fields$env, env)
})

test_that("`format_log()` omits ANSI colours unless requested", {
  old <- options(cli.num_colors = 256L)
  on.exit(options(old), add = TRUE)

  event <- list(
    time = as.POSIXct("2025-01-03 13:53:58", tz = "Africa/Nairobi"),
    level = "WARN",
    msg = "hello",
    fields = list(path = "/", status = 404L)
  )

  expect_false(cli::ansi_has_any(format_log(event)))
  styled <- format_log(event, colour = TRUE)
  expect_true(cli::ansi_has_any(styled))
  expect_identical(cli::ansi_strip(styled), format_log(event))

  options(cli.num_colors = 1L)
  expect_false(cli::ansi_has_any(format_log(event, colour = TRUE)))

  expect_error(format_log(event, colour = "yes"), "`TRUE` or `FALSE`")
})

test_that("a request is logged once it is answered", {
  app <- Ambiorix$new()
  app$get("/", function(req, res) res$send("ok"))
  app$get("/error", function(req, res) stop("boom"))
  app$get("/async", function(req, res) {
    promises::then(promises::promise_resolve(1L), function(value) {
      res$send("ok")
    })
  })
  private <- app$.__enclos_env__$private
  private$.compile()

  events <- logged({
    private$.call(mockRequest()$body)
    private$.call(mockRequest(path = "/nope")$body)
    private$.call(mockRequest(path = "/error")$body)
  })

  expect_identical(
    vapply(
      events,
      function(event) {
        paste(
          event$level,
          event$msg,
          event$fields$path,
          event$fields$status
        )
      },
      ""
    ),
    c(
      "INFO request / 200",
      "WARN request /nope 404",
      "ERROR Request error /error ",
      "ERROR request /error 500"
    )
  )
  expect_identical(events[[3L]]$fields$error, "boom")
  expect_identical(events[[1L]]$fields$method, "GET")
  expect_true(is.integer(events[[1L]]$fields$duration_ms))

  events <- logged({
    out <- private$.call(mockRequest(path = "/async")$body)
    expect_true(promises::is.promise(out))
    while (!later::loop_empty()) {
      later::run_now()
    }
  })
  expect_identical(events[[1L]]$fields$status, 200L)
})

test_that("`.call()` safely logs non-response `not_found` and rejected promises", {
  resolve <- function(promise) {
    out <- NULL
    promises::then(promise, function(value) out <<- value)
    while (!later::loop_empty()) {
      later::run_now()
    }
    out
  }

  # sync `not_found` returning NULL
  app <- Ambiorix$new()
  app$not_found <- function(req, res) NULL
  private <- app$.__enclos_env__$private
  private$.compile()

  events <- logged(resp <- private$.call(mockRequest(path = "/nope")$body))
  expect_true(is_response(resp))
  expect_identical(resp$status, 206L)
  expect_identical(events[[1L]]$fields$status, 206L)

  # async `not_found` resolving to NULL
  app$not_found <- function(req, res) promises::promise_resolve(NULL)
  events <- logged(
    resp <- resolve(private$.call(mockRequest(path = "/nope")$body))
  )
  expect_true(is_response(resp))
  expect_identical(resp$status, 206L)
  expect_identical(events[[1L]]$fields$status, 206L)

  # async `not_found` rejecting
  app$not_found <- function(req, res) {
    promises::promise_reject(simpleError("missing failed"))
  }
  events <- logged(
    resp <- resolve(private$.call(mockRequest(path = "/nope")$body))
  )
  expect_true(is_response(resp))
  expect_identical(resp$status, 500L)
  expect_identical(
    vapply(events, function(e) paste(e$level, e$msg), ""),
    c("ERROR Request error", "ERROR request")
  )
  expect_identical(events[[1L]]$fields$error, "missing failed")
  expect_identical(events[[2L]]$fields$status, 500L)

  # async `error` handler rejecting
  app2 <- Ambiorix$new()
  app2$get("/boom", function(req, res) stop("route boom"))
  app2$error <- function(req, res, error) {
    promises::promise_reject(simpleError("error handler boom"))
  }
  private2 <- app2$.__enclos_env__$private
  private2$.compile()

  events <- logged(
    resp <- resolve(private2$.call(mockRequest(path = "/boom")$body))
  )
  expect_true(is_response(resp))
  expect_identical(resp$status, 500L)
  expect_identical(
    vapply(events, function(e) paste(e$level, e$msg), ""),
    c("ERROR Request error", "ERROR Request error", "ERROR request")
  )
  expect_identical(events[[1L]]$fields$error, "route boom")
  expect_identical(events[[2L]]$fields$error, "error handler boom")
  expect_identical(events[[3L]]$fields$status, 500L)
})
