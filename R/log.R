#' Log
#'
#' Log an event: a message and any number of named fields. Ambiorix logs
#' through the same functions, so the events of an application and those of
#' the server share a format and a destination.
#'
#' @param msg String /// Required. \cr
#'            The message.
#'
#' @param ... Named values /// Optional. \cr
#'            Fields of the event, e.g. `user = 2L`.
#'
#' @section Options:
#' - `ambiorix.log.level`: the lowest level to log, one of `"DEBUG"`,
#'   `"INFO"` (default), `"WARN"` or `"ERROR"`.
#' - `ambiorix.log.format`: how an event is printed, `"pretty"` (default) or
#'   `"json"`, see [format_log()].
#' - `ambiorix.log.sink`: a function that accepts an event and writes it
#'   somewhere. Defaults to printing the event formatted by [format_log()].
#'
#' Nothing is logged by an application created with
#' `Ambiorix$new(log = FALSE)`.
#'
#' @examples
#' log_info("Listing users")
#' log_warn("Slow query", table = "users", duration_ms = 1200)
#'
#' # one JSON object per line:
#' options(ambiorix.log.format = "json")
#' log_error("Could not reach the database", host = "db.internal")
#'
#' # write to a file instead:
#' file <- tempfile(fileext = ".log")
#' options(
#'   ambiorix.log.sink = function(event) {
#'     cat(format_log(event), "\n", sep = "", file = file, append = TRUE)
#'   }
#' )
#' log_info("Written to a file")
#' readLines(file)
#'
#' options(ambiorix.log.format = NULL, ambiorix.log.sink = NULL)
#'
#' @return The event (invisibly): a named list of `time`, `level`, `msg` and
#' `fields`. `NULL` when the event is not logged.
#'
#' @name log
#' @export
log_debug <- function(msg, ...) {
  log_event("DEBUG", msg, ...)
}

#' @rdname log
#' @export
log_info <- function(msg, ...) {
  log_event("INFO", msg, ...)
}

#' @rdname log
#' @export
log_warn <- function(msg, ...) {
  log_event("WARN", msg, ...)
}

#' @rdname log
#' @export
log_error <- function(msg, ...) {
  log_event("ERROR", msg, ...)
}

#' @keywords internal
#' @noRd
log_event <- function(level, msg, ...) {
  assert_that(not_missing(msg))
  assert_that(is_string(msg))

  levels <- c("DEBUG", "INFO", "WARN", "ERROR")
  level_opt <- getOption("ambiorix.log.level", "INFO")
  threshold <- if (is_string(level_opt)) {
    match(level_opt, levels)
  } else {
    NA_integer_
  }
  if (is.na(threshold)) {
    stop(
      "The `ambiorix.log.level` option must be one of: ",
      toString(dQuote(levels, FALSE))
    )
  }

  if (!.globals$log || match(level, levels) < threshold) {
    return(invisible())
  }

  fields <- list(...)
  if (sum(nzchar(names(fields))) != length(fields)) {
    stop("Every field passed in `...` must be named")
  }

  dupes <- unique(names(fields)[duplicated(names(fields))])
  if (length(dupes)) {
    stop("Duplicate field names in `...`: ", toString(dQuote(dupes, FALSE)))
  }

  event <- list(
    time = Sys.time(),
    level = level,
    msg = msg,
    fields = fields
  )

  sink <- getOption(
    "ambiorix.log.sink",
    function(event) writeLines(format_log(event, colour = TRUE))
  )
  sink(event)

  invisible(event)
}

#' Format a log event
#'
#' Format an event logged by [log_info()] and the like into a line of text.
#' Useful in a custom `ambiorix.log.sink`.
#'
#' @param event Named list /// Required. \cr
#'              The event: `time`, `level`, `msg` and `fields`.
#'
#' @param format String /// Optional. \cr
#'               Either `"pretty"`, for people, or `"json"`, for machines. \cr
#'               Defaults to the `ambiorix.log.format` option, `"pretty"`.
#'
#' @param colour Logical /// Optional. \cr
#'               Whether to colour the level symbol in `"pretty"` format when
#'               the session supports ANSI colours. \cr
#'               Defaults to `FALSE`.
#'
#' @examples
#' event <- log_info("Listing users", page = 2L)
#'
#' format_log(event)
#' format_log(event, format = "json")
#'
#' @return A string. The time is written as in RFC 3339.
#'
#' @export
format_log <- function(
  event,
  format = getOption("ambiorix.log.format", "pretty"),
  colour = FALSE
) {
  assert_that(not_missing(event))
  assert_that(is_flag(colour))
  json <- match.arg(format, c("pretty", "json")) == "json"

  # `%z` is +0300, RFC 3339 wants +03:00
  event$time <- sub(
    "([+-]\\d{2})(\\d{2})$",
    "\\1:\\2",
    format(
      event$time,
      if (json) "%Y-%m-%dT%H:%M:%S%z" else "%Y-%m-%d %H:%M:%S%z"
    )
  )

  fields <- if (length(event$fields)) {
    lapply(event$fields, sanitise_log_field)
  } else {
    list()
  }

  if (json) {
    event$fields <- if (length(fields)) fields else NULL
    return(yyjsonr::write_json_str(event, auto_unbox = TRUE))
  }

  symbol <- switch(
    EXPR = event$level,
    DEBUG = cli::symbol$bullet,
    INFO = cli::symbol$info,
    WARN = cli::symbol$warning,
    ERROR = cli::symbol$cross
  )
  if (colour && !is.null(symbol)) {
    symbol <- switch(
      EXPR = event$level,
      DEBUG = cli::col_grey(symbol),
      INFO = cli::col_blue(symbol),
      WARN = cli::col_yellow(symbol),
      ERROR = cli::col_red(symbol)
    )
  }

  values <- vapply(
    fields,
    function(value) {
      if (is.null(value)) {
        return("null")
      }
      if (is.list(value)) {
        return(yyjsonr::write_json_str(value, auto_unbox = TRUE))
      }
      value <- paste(as.character(value), collapse = ",")
      if (grepl("[[:space:]=\"]", value) || !nzchar(value)) {
        value <- encodeString(value, quote = "\"")
      }
      value
    },
    character(1L)
  )

  msg <- gsub("\n", "\\n", event$msg, fixed = TRUE)
  msg <- gsub("\r", "\\r", msg, fixed = TRUE)

  paste(
    c(
      event$time,
      formatC(event$level, width = -5L),
      symbol,
      msg,
      if (length(fields)) paste0(names(fields), "=", values)
    ),
    collapse = " "
  )
}

#' @keywords internal
#' @noRd
sanitise_log_field <- function(x) {
  if (is.null(x)) {
    return(NULL)
  }
  if (is.complex(x)) {
    return(as.character(x))
  }
  if (is.atomic(x)) {
    return(x)
  }
  if (inherits(x, "condition")) {
    return(conditionMessage(x))
  }
  if (inherits(x, "POSIXlt")) {
    return(as.POSIXct(x))
  }
  if (is.data.frame(x)) {
    x[] <- lapply(x, sanitise_log_field)
    return(x)
  }
  if (!is.object(x) && is.list(x)) {
    return(lapply(x, sanitise_log_field))
  }
  paste0("<", class(x)[[1L]], ">")
}
