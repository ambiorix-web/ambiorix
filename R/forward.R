#' Forward Method
#'
#' @description
#' Deprecated. A request is answered by the one route that matches it:
#' there is no next route to move on to.
#'
#' - In a middleware, return `NULL` to carry on. A middleware that returns
#'   `forward()` still does.
#' - In a handler it is an error: call the other handler instead.
#'
#' @return An object of class `forward`.
#'
#' @examples
#' app <- Ambiorix$new()
#'
#' hello <- function(req, res) {
#'   res$send("Hello")
#' }
#'
#' # instead of `forward()`: call the other handler
#' app$get("/next", function(req, res) {
#'   hello(req, res)
#' })
#'
#' if (interactive()) {
#'   app$start()
#' }
#'
#' @export
forward <- function() {
  # once per session: a middleware calls it on every request
  if (!.globals$forward_warned) {
    .globals$forward_warned <- TRUE
    .Deprecated(
      msg = paste(
        "`forward()` is deprecated: return `NULL` from a middleware,",
        "and call the other handler from a handler."
      )
    )
  }

  structure("next", class = "forward")
}

#' @export
print.forward <- function(x, ...) {
  cat("Using next method")
}

#' @keywords internal
is_forward <- function(x) {
  inherits(x, "forward")
}

#' Refuse a Handler's `forward()`
#'
#' @param out What the handler returned.
#'
#' @return `out`, unless it is a `forward()`, which is an error.
#'
#' @keywords internal
#' @noRd
no_forward <- function(out) {
  if (is_forward(out)) {
    stop(
      "A handler can no longer `forward()` to the next route: ",
      "call the other handler instead",
      call. = FALSE
    )
  }

  out
}
