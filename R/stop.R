#' Stop
#'
#' Deprecated, does nothing: `app$start()` blocks until it is interrupted,
#' which stops the server.
#'
#' @return `NULL` (invisibly)
#' @examples
#' if (interactive()) {
#'   stop_all()
#' }
#' @export
stop_all <- function() {
  .Deprecated(
    msg = paste(
      "`stop_all()` is deprecated and does nothing:",
      "interrupt `app$start()` to stop the server."
    )
  )
  invisible(NULL)
}
