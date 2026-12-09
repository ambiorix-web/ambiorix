Route <- R6::R6Class(
  "Route",
  public = list(
    path = NULL,
    components = list(),
    pattern = NULL,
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
    # split the full path, `parent` included, into components and build the
    # pattern from them: a `:token` matches one segment. `full_path` is that
    # path as it is matched, for everything that shows or compares it
    compile = function(parent = "") {
      path <- paste0(parent, self$path)
      self$full_path <- normalise_path(path)

      if (!nzchar(self$full_path)) {
        self$full_path <- "/"
      }

      components <- strsplit(
        x = path,
        split = "(?<=.)(?=[:/])",
        perl = TRUE
      )[[1]]
      components <- components[components != "/"]
      components <- gsub(pattern = "/", replacement = "", x = components)

      if (!length(components)) {
        components <- ""
      }

      self$components <- lapply(
        X = components,
        FUN = function(component) {
          list(
            dynamic = grepl(pattern = ":", x = component, fixed = TRUE),
            name = gsub(pattern = ":|$", replacement = "", x = component)
          )
        }
      )

      dynamic <- vapply(
        X = self$components,
        FUN = function(comp) comp$dynamic,
        FUN.VALUE = logical(1)
      )
      pattern <- vapply(
        X = self$components,
        FUN = function(comp) comp$name,
        FUN.VALUE = character(1)
      )
      self$params <- pattern[dynamic]

      if (!is.null(.globals$pathToPattern)) {
        self$pattern <- .globals$pathToPattern(self$full_path)
        return(invisible(self))
      }

      pattern[dynamic] <- "[^/]+"
      self$pattern <- paste0("^/", paste0(pattern, collapse = "/"), "$")
      invisible(self)
    },
    print = function() {
      cli::cli_rule("Ambiorix", right = "route")
      message("Only used internally")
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

#' Path to pattern
#'
#' Identify a function as a path to pattern function;
#' a function that accepts a path and returns a matching pattern.
#'
#' @param path Function /// Required. \cr
#'             A function that accepts a character vector of length 1 and
#'             returns another character vector of length 1.
#'
#' @examples
#' fn <- function(path) {
#'   pattern <- gsub(":([^/]+)", "(\\\\w+)", path)
#'   paste0("^", pattern, "$")
#' }
#'
#' path_to_pattern <- as_path_to_pattern(fn)
#'
#' path <- "/dashboard/profile/:user_id"
#' pattern <- path_to_pattern(path) # "^/dashboard/profile/(\\w+)$"
#'
#' @return Object of class "pathToPattern".
#' @export
as_path_to_pattern <- function(path) {
  assert_that(is_function(path))

  structure(
    path,
    class = c(
      "pathToPattern",
      class(path)
    )
  )
}


#' @export
print.pathToPattern <- function(x, ...) {
  cli::cli_alert_info("A path to pattern converter")
}

#' @keywords internal
#' @noRd
is_path_to_pattern <- function(obj) {
  inherits(obj, "pathToPattern")
}
