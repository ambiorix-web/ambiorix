# the events logged while `code` runs
logged <- function(code, ...) {
  events <- list()
  old <- options(
    ambiorix.log.sink = function(event) {
      events[[length(events) + 1L]] <<- event
    },
    ...
  )
  on.exit(options(old), add = TRUE)

  code
  events
}
