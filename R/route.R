Route <- R6::R6Class(
  "Route",
  public = list(
    path = NULL,
    params = NULL,
    basepath = NULL,
    full_path = NULL,
    method = NULL,
    handler = NULL,
    error = NULL,
    middleware = NULL,
    docs = NULL,
    initialize = function(
      path,
      method = NULL,
      handler = NULL,
      error = NULL,
      middleware = NULL,
      docs = NULL
    ) {
      assert_that(not_missing(path))

      self$method <- method
      self$handler <- handler
      self$error <- error
      self$middleware <- middleware
      self$docs <- docs

      # remove query
      self$path <- gsub(
        pattern = "\\?.*$",
        replacement = "",
        x = path
      )
    },
    # resolve the full path, `parent` included, and the names of its
    # `:param` segments: mongoose does the matching
    compile = function(parent = "") {
      self$full_path <- normalise_path(paste0(parent, self$path))

      if (!nzchar(self$full_path)) {
        self$full_path <- "/"
      }

      self$params <- sub(
        pattern = "^:",
        replacement = "",
        x = regmatches(
          self$full_path,
          gregexpr("(?<=/):[^/]+", self$full_path, perl = TRUE)
        )[[1]]
      )
      invisible(self)
    },
    # the route as one line: the path is the full one once compiled, with
    # the part that comes from the router it is on dimmed. Its middleware
    # and notes come after a tab, for `Routing$format()` to line up
    format = function() {
      method <- if (length(self$method) > 1L) "ALL" else self$method
      colour <- switch(
        method,
        GET = cli::col_green,
        POST = cli::col_blue,
        PUT = cli::col_yellow,
        PATCH = cli::col_cyan,
        DELETE = cli::col_red,
        OPTIONS = cli::col_magenta,
        identity
      )
      path <- self$full_path %||% self$path
      inherited <- self$basepath %||% ""

      if (startsWith(path, paste0(inherited, "/"))) {
        path <- substring(path, nchar(inherited) + 1L)
      } else {
        inherited <- ""
      }

      out <- paste0(
        cli::style_bold(colour(formatC(method, width = -9L))),
        cli::style_dim(inherited),
        gsub("(:[^/]+)", cli::col_yellow("\\1"), path)
      )

      notes <- c(
        if (!is.null(self$docs)) "docs",
        if (!is.null(self$error)) "error handler"
      )
      notes <- c(
        if (length(self$middleware)) {
          labels <- vapply(self$middleware, format, character(1))
          paste0(
            cli::style_dim("["),
            paste0(labels, collapse = ", "),
            cli::style_dim("]")
          )
        },
        if (length(notes)) cli::style_dim(paste0(notes, collapse = ", "))
      )

      if (!length(notes)) {
        return(out)
      }

      paste0(out, "\t", paste0(notes, collapse = "  "))
    }
  )
)

#' Middleware
#'
#' Mark a function as a middleware and label it, so it can be told apart
#' when an app or a router is printed.
#'
#' The label is the expression the middleware was registered with, e.g.
#' `auth` for `app$use(auth)`. A function written in place has no name, it
#' is labelled `<anonymous>`, followed by where it was written when R kept
#' its source reference (see `options(keep.source = TRUE)`).
#'
#' @param fn Function /// Required. \cr
#'           The middleware.
#'
#' @param expr Language object /// Optional. \cr
#'             The expression `fn` was registered with. \cr
#'             Defaults to `NULL`, an anonymous middleware.
#'
#' @return `fn`, of class "ambiorix_middleware".
#'
#' @keywords internal
#' @noRd
as_middleware <- function(fn, expr = NULL) {
  label <- "<anonymous>"
  inline <- is.call(expr) && identical(expr[[1]], quote(`function`))

  if (!is.null(expr) && !inline) {
    lines <- deparse(expr)
    label <- paste0(lines[[1]], if (length(lines) > 1L) "...")
  }

  structure(
    fn,
    class = union("ambiorix_middleware", class(fn)),
    label = label
  )
}

#' The Expression an Item of a List Was Written As
#'
#' `auth` for the first item of `list(auth, log)`, and `mws[[1]]` for the
#' first item of a list passed by name.
#'
#' @param expr Language object /// Required. \cr
#'             The expression the list was passed as.
#'
#' @param i Integer /// Required. \cr
#'          Position of the item.
#'
#' @return A language object.
#'
#' @keywords internal
#' @noRd
list_item_expr <- function(expr, i) {
  if (is.call(expr) && identical(expr[[1]], quote(list)) && length(expr) > i) {
    return(expr[[i + 1L]])
  }

  call("[[", expr, as.numeric(i))
}

#' @export
format.ambiorix_middleware <- function(x, ...) {
  label <- attr(x, "label")
  ref <- attr(x, "srcref")

  if (label != "<anonymous>" || is.null(ref)) {
    return(label)
  }

  file <- attr(ref, "srcfile")$filename
  wd <- paste0(getwd(), "/")

  if (startsWith(file, wd)) {
    file <- substring(file, nchar(wd) + 1L)
  }

  paste(label, cli::style_dim(paste0(file, ":", ref[[1]])))
}

#' @export
print.ambiorix_middleware <- function(x, ...) {
  cli::cli_verbatim(format(x))
  invisible(x)
}
