#' Answer Requests With a Running App
#'
#' `app$start()` blocks, so the client runs inside its event loop, and stops
#' it with a condition once every request is answered.
#'
#' @param app Ambiorix app instance /// Required.
#'
#' @param client Function /// Required.
#'               Called on each turn of the loop with the app's port; returns
#'               `TRUE` when done.
#'
#' @keywords internal
#' @noRd
with_server <- function(app, client, port = random_port()) {
  deadline <- Sys.time() + 10

  tick <- function() {
    if (client(port)) {
      stop(structure(
        class = c("served", "error", "condition"),
        list(message = "served", call = NULL)
      ))
    }
    if (Sys.time() > deadline) {
      stop("the server did not answer in time")
    }
    later::later(tick, 0.001)
  }

  cancel <- later::later(tick)
  on.exit(cancel())

  tryCatch(
    utils::capture.output(
      app$start(host = "127.0.0.1", port = port, open = FALSE)
    ),
    served = function(condition) NULL
  )
  invisible()
}

#' @param req The request to send: a [mockRequest()], or the
#'            `mongoose::Request` it wraps.
#'
#' @return The response: a list of `status`, `headers` and `body`, a string.
#'
#' @keywords internal
#' @noRd
serve <- function(app, req = mockRequest()) {
  if (inherits(req, "Request")) {
    req <- req$body
  }

  pool <- curl::new_pool()
  sent <- FALSE
  out <- NULL

  with_server(app, function(port) {
    if (!sent) {
      sent <<- TRUE
      headers <- req@headers[
        !names(req@headers) %in% c("host", "connection", "accept-encoding")
      ]
      handle <- curl::new_handle(
        customrequest = req@method,
        path_as_is = TRUE,
        followlocation = FALSE
      )
      if (length(req@body)) {
        curl::handle_setopt(
          handle,
          postfieldsize = length(req@body),
          postfields = req@body
        )
      }
      curl::handle_setheaders(handle, .list = as.list(headers))
      curl::curl_fetch_multi(
        url = paste0(
          "http://127.0.0.1:",
          port,
          req@path,
          if (nzchar(req@query)) paste0("?", req@query)
        ),
        done = function(res) out <<- res,
        fail = function(message) out <<- simpleError(message),
        pool = pool,
        handle = handle
      )
    }
    curl::multi_run(timeout = 0, pool = pool)
    !is.null(out)
  })

  if (inherits(out, "error")) {
    stop(out)
  }

  list(
    status = out$status_code,
    headers = curl::parse_headers_list(out$headers),
    body = rawToChar(out$content),
    raw = out$content
  )
}
