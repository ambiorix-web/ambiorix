#' Convert to a Mongoose Response
#'
#' The one place an ambiorix response becomes what `mongoose::run()` sends.
#'
#' @param res Response /// Required. \cr
#'            An ambiorix response, see [response()].
#'
#' @return A `mongoose::Response`.
#'
#' @keywords internal
#' @noRd
as_mongoose_response <- function(res) {
  # a header may hold several values: it is sent once per value
  headers <- lapply(res$headers, as.character)
  headers <- stats::setNames(
    as.character(unlist(headers, use.names = FALSE)),
    rep(as.character(names(headers)), lengths(headers))
  )
  # mongoose sets it from the body, and refuses one of ours
  headers <- headers[tolower(names(headers)) != "content-length"]

  body <- res$body
  if (!is.raw(body)) {
    body <- paste(as.character(body), collapse = "\n")
  }

  mongoose::Response(body = body, status = res$status, headers = headers)
}

#' Open an Ambiorix Request
#'
#' Pairs the mongoose request with the ambiorix request and response that
#' every middleware, the handler and the error handler of one request share.
#'
#' @param req mongoose::Request /// Required.
#'
#' @return `req` carrying the pair, or a `mongoose::Response` when the request
#' is malformed.
#'
#' @keywords internal
#' @noRd
open_request <- function(req) {
  tryCatch(
    mongoose::set_local(
      req,
      "ambiorix",
      list(req = Request$new(req), res = Response$new())
    ),
    ambiorix_bad_request = function(error) {
      .globals$errorLog$log(
        req@method,
        "on",
        req@path,
        "-",
        conditionMessage(error)
      )
      as_mongoose_response(response("400: Bad Request", status = 400L))
    }
  )
}

#' Convert to Mongoose Callbacks
#'
#' Turn functions of the ambiorix request and response into what mongoose
#' calls, on a request that went through `open_request()`.
#'
#' - `as_mongoose_middleware()`: any value but a response carries on, where
#'   mongoose only takes `NULL`.
#' - `as_mongoose_handler()`: answers 206 when `fn` returns no response.
#' - `as_mongoose_on_error()`: `fn` also gets the error.
#'
#' @param fn Function /// Required.
#'
#' @return A function.
#'
#' @keywords internal
#' @noRd
as_mongoose_middleware <- function(fn) {
  force(fn)

  convert <- function(out) {
    if (is_response(out)) as_mongoose_response(out)
  }

  function(req) {
    pair <- req@locals$ambiorix
    when_ready(fn(pair$req, pair$res), convert)
  }
}

#' @keywords internal
#' @noRd
as_mongoose_handler <- function(fn) {
  force(fn)

  convert <- function(out) {
    as_mongoose_response(
      no_forward(out) %response%
        response("Must return a response", status = 206L)
    )
  }

  function(req) {
    pair <- req@locals$ambiorix
    when_ready(fn(pair$req, pair$res), convert)
  }
}

#' @keywords internal
#' @noRd
as_mongoose_on_error <- function(fn) {
  force(fn)

  function(req, error) {
    pair <- req@locals$ambiorix

    # the request could not be read
    if (is.null(pair)) {
      return(answer_error(req, error))
    }

    .globals$errorLog$log(
      req@method,
      "on",
      req@path,
      "-",
      conditionMessage(error)
    )
    tryCatch(
      as_mongoose_response(
        fn(pair$req, pair$res, error) %response%
          response("Must return a response", status = 206L)
      ),
      error = function(error) answer_error(req, error)
    )
  }
}

#' Answer an Error No Error Handler Could
#'
#' @param req mongoose::Request /// Required.
#'
#' @param error Condition /// Required.
#'
#' @return A `mongoose::Response`.
#'
#' @keywords internal
#' @noRd
answer_error <- function(req, error) {
  .globals$errorLog$log(
    req@method,
    "on",
    req@path,
    "-",
    conditionMessage(error)
  )
  as_mongoose_response(response_500())
}

#' Convert a Value, or What a Promise Resolves To
#'
#' @param x Object /// Required.
#'
#' @param convert Function /// Required.
#'
#' @return The converted value, or a promise of it.
#'
#' @keywords internal
#' @noRd
when_ready <- function(x, convert) {
  if (promises::is.promising(x)) {
    return(promises::then(promises::as.promise(x), convert))
  }

  convert(x)
}

#' Find a Free Port
#'
#' @return Integer. A port nothing listens on.
#'
#' @keywords internal
#' @noRd
random_port <- function() {
  for (i in 1:20) {
    # not `sample()`: a script that sets a seed would always get the same port
    port <- 1024L + as.integer((as.numeric(Sys.time()) * 1e6) %% 48000)
    socket <- tryCatch(
      suppressWarnings(serverSocket(port)),
      error = function(error) NULL
    )

    if (!is.null(socket)) {
      close(socket)
      return(port)
    }
  }

  stop("Cannot find a free port", call. = FALSE)
}
