#' Plain Responses
#'
#' Plain HTTP Responses.
#'
#' @param body String /// Optional. \cr
#'             Body of the response. \cr
#'             Defaults to a message matching the status.
#'
#' @param headers Named list /// Optional. \cr
#'                HTTP headers. \cr
#'                Defaults to `list("Content-Type" = content_html())`.
#'
#' @param status Integer /// Optional. \cr
#'               Response status. \cr
#'               Defaults to the status the function is named after.
#'
#' @examples
#' app <- Ambiorix$new()
#'
#' # html
#' app$get("/", function(req, res){
#'  res$send("hello!")
#' })
#'
#' # text
#' app$get("/text", function(req, res){
#'  res$text("hello!")
#' })
#'
#' if(interactive())
#'  app$start()
#'
#' @name responses
#' @return An Ambiorix response.
#' @export
response <- function(body, headers = list(), status = 200L) {
  assert_that(not_missing(body))
  res <- list(
    status = as.integer(status),
    headers = headers,
    body = convert_body(body)
  )
  construct_response(res)
}

#' @rdname responses
#' @export
response_404 <- function(
  body = "404: Not found",
  headers = list("Content-Type" = content_html()),
  status = 404L
) {
  res <- list(
    status = as.integer(status),
    headers = headers,
    body = convert_body(body)
  )
  construct_response(res)
}

#' @rdname responses
#' @export
response_500 <- function(
  body = "500: Server Error",
  headers = list("Content-Type" = content_html()),
  status = 500L
) {
  res <- list(
    status = as.integer(status),
    headers = headers,
    body = convert_body(body)
  )
  construct_response(res)
}

#' Convert body
#'
#' Body may only be a character vector of length 1.
#'
#' @param body Object /// Required. \cr
#'             Body of the response.
#'
#' @keywords internal
#' @noRd
convert_body <- function(body) {
  UseMethod("convert_body")
}

#' @export
convert_body.default <- function(body) {
  # by default, do not force conversion to character. see
  # https://github.com/ambiorix-web/ambiorix/issues/44
  body
}

#' @export
convert_body.factor <- function(body) {
  as.character(body)
}

#' @export
convert_body.shiny.tag <- function(body) {
  render_htmltools(body)
}

#' @export
convert_body.shiny.tag.list <- function(body) {
  render_htmltools(body)
}

#' Construct Response
#'
#' @noRd
#' @keywords internal
construct_response <- function(res) {
  structure(res, class = c(class(res), "ambiorixResponse"))
}

inline_dependencies <- function(deps) {
  lapply(
    X = deps,
    FUN = function(dep) {
      if (!length(dep$src) || !length(dep$src$file)) {
        return()
      }

      f <- function(file_name, type = c("text/css", "application/javascript")) {
        type <- match.arg(arg = type)
        tag <- switch(
          EXPR = type,
          "text/css" = htmltools::tags$style,
          "application/javascript" = htmltools::tags$script
        )

        content <- paste0(
          read_lines(file.path(dep$src$file, file_name)),
          collapse = "\n"
        )

        tag(type = type, htmltools::HTML(content))
      }

      scripts <- lapply(
        X = dep$script,
        FUN = f,
        type = "application/javascript"
      )
      styles <- lapply(X = dep$stylesheet, FUN = f, type = "text/css")

      list(scripts, styles)
    }
  )
}

render_htmltools <- function(x) {
  # if it has a <html> tag we assume
  # it's a document and render with
  # dependencies, etc.
  # otherwise we just render the tags.
  q <- htmltools::tagQuery(x)

  if (!length(q$closest("html")$selectedTags())) {
    return(htmltools::renderTags(x)$html)
  }

  deps <- htmltools::resolveDependencies(
    dependencies = htmltools::findDependencies(x)
  )
  inline_deps <- inline_dependencies(deps)

  # htmltools::renderDependencies(..., srcType = "href")
  # does not work
  rendered_deps <- htmltools::renderDependencies(deps)
  href_deps <- grep("http", strsplit(rendered_deps, "\n")[[1]], value = TRUE)
  href_deps <- paste0(href_deps, collapse = "\n")

  # add <body> if not present, and enclose all children tags within it, <head> tags will
  # be extracted thanks to htmltools::renderTags
  if (!length(q$find("body")$selectedTags())) {
    q$closest("html")$empty()$append(htmltools::tags$body(x$children))
  }

  # add <head> if not present
  if (!length(q$find("head")$selectedTags())) {
    q$closest("html")$prepend(htmltools::tags$head())
  }

  # add encoding and dependencies for the first selected tag this avoid duplicates as
  # append *appends* for each selected tag
  q$closest("html")$find("head")$filter(
    function(x, i) {
      i == 1
    }
  )$prepend(
    htmltools::tags$meta(charset = "UTF-8")
  )$append(
    htmltools::HTML(href_deps),
    inline_deps
  )

  # add placeholder for head tag children
  q$closest("html")$prepend(htmltools::HTML(
    "<head>\n<!--HEAD_CONTENT-->\n</head>"
  ))
  # get all tags and render
  x <- q$allTags()
  rendered <- htmltools::renderTags(x)

  paste0(
    "<!DOCTYPE html>\n",
    sub(
      pattern = "<!--HEAD_CONTENT-->",
      replacement = rendered$head,
      x = rendered$html,
      fixed = TRUE
    )
  )
}

#' @export
print.ambiorixResponse <- function(x, ...) {
  message("An ambiorix response")
}

#' @keywords internal
is_response <- function(obj) {
  inherits(obj, "ambiorixResponse")
}

#' Response
#'
#' Response class to generate responses sent from the server.
#'
#' @field status Status of the response, defaults to `200L`.
#' @field headers Named list of headers.
#'
#' @return A Response object.
#' @examples
#' if (interactive()) {
#'   library(ambiorix)
#'
#'   app <- Ambiorix$new()
#'
#'   app$get("/", function(req, res) {
#'     # print(res)
#'     res$send("Using {ambiorix}!")
#'   })
#'
#'   app$start()
#' }
#' @export
Response <- R6::R6Class(
  "Response",
  lock_objects = FALSE,
  public = list(
    #' @details Set the status of the response.
    #'
    #' @param status Integer /// Required. \cr
    #'   The status to set.
    #'
    set_status = function(status) {
      assert_that(not_missing(status))
      private$.status <- status
      invisible(self)
    },
    #' @details Send a plain HTML response.
    #'
    #' @param body Object /// Required. \cr
    #'   Body of the response.
    #'
    send = function(body) {
      response(
        body = body,
        headers = private$.get_headers(),
        status = private$.get_status()
      )
    },
    #' @details Send a plain HTML response, pre-processed with sprintf.
    #'
    #' @param body String /// Required. \cr
    #'   Body of the response, a [sprintf()] format.
    #'
    #' @param ... Key=Value pairs /// Optional. \cr
    #'   Passed to `...` of [sprintf()].
    #'
    sendf = function(body, ...) {
      response(
        body = sprintf(body, ...),
        headers = private$.get_headers(),
        status = private$.get_status()
      )
    },
    #' @details Send a plain text response.
    #'
    #' @param body Object /// Required. \cr
    #'   Body of the response.
    #'
    text = function(body) {
      self$header_content_plain()

      response(
        body = body,
        headers = private$.get_headers(),
        status = private$.get_status()
      )
    },
    #' @details Send a file.
    #'
    #' @param file String /// Required. \cr
    #'   Path to the file to send.
    #'
    send_file = function(file) {
      assert_that(not_missing(file))
      if (!file.exists(file)) {
        stop(sprintf("Cannot find %s", file), call. = FALSE)
      }

      body <- readBin(
        con = file,
        what = "raw",
        n = file.info(file)$size
      )

      self$header(
        name = "Content-Type",
        value = mime::guess_type(file = file)
      )

      response(
        body = body,
        headers = private$.get_headers(),
        status = private$.get_status()
      )
    },
    #' @details Redirect to a path or URL.
    #'
    #' @param path String /// Required. \cr
    #'   Path or URL to redirect to.
    #'
    redirect = function(path) {
      status <- private$.get_status()

      # for redirection, must start with a "3". if not, default
      # to 302. see #138.
      if (!startsWith(x = as.character(status), prefix = "3")) {
        status <- 302L
      }

      self$header(
        name = "Location",
        value = path
      )

      response(
        body = "",
        headers = private$.get_headers(),
        status = status
      )
    },
    #' @details Render a template file.
    #'
    #' @param file String /// Required. \cr
    #'   Path to the template file.
    #'
    #' @param data Named list /// Optional. \cr
    #'   Data to fill `[% tags %]` with. \cr
    #'   Defaults to `list()`.
    #'
    render = function(file, data = list()) {
      assert_that(not_missing(file))
      if (!file.exists(file)) {
        stop(sprintf("Cannot find %s", file), call. = FALSE)
      }

      response(
        body = private$.render_template(file, data),
        headers = private$.get_headers(),
        status = private$.get_status()
      )
    },
    #' @details Render an object as JSON.
    #'
    #' @param body Object /// Required. \cr
    #'   Body of the response.
    #'
    #' @param ... Key=Value pairs /// Optional. \cr
    #'   Additional named arguments passed to the serialiser.
    #'
    json = function(body, ...) {
      self$header_content_json()

      response(
        body = serialise(body, ...),
        headers = private$.get_headers(),
        status = private$.get_status()
      )
    },
    #' @details Sends a comma separated value file
    #'
    #' @param data Data frame /// Required. \cr
    #'   The data to convert to CSV.
    #'
    #' @param name String /// Optional. \cr
    #'   Name of the file, without its extension. \cr
    #'   Defaults to `"data"`.
    #'
    #' @param ... Key=Value pairs /// Optional. \cr
    #'   Additional arguments passed to [readr::format_csv()].
    #'
    csv = function(data, name = "data", ...) {
      assert_that(not_missing(data))
      check_installed("readr")

      name <- sprintf("attachment;charset=UTF-8;filename=%s.csv", name)
      self$header(
        name = "Content-Disposition",
        value = name
      )
      self$header_content_csv()

      data <- readr::format_csv(x = data, ...)

      response(
        body = data,
        header = private$.get_headers(),
        status = private$.get_status()
      )
    },
    #' @details Sends a tab separated value file
    #'
    #' @param data Data frame /// Required. \cr
    #'   The data to convert to TSV.
    #'
    #' @param name String /// Optional. \cr
    #'   Name of the file, without its extension. \cr
    #'   Defaults to `"data"`.
    #'
    #' @param ... Key=Value pairs /// Optional. \cr
    #'   Additional arguments passed to [readr::format_tsv()].
    #'
    tsv = function(data, name = "data", ...) {
      assert_that(not_missing(data))
      check_installed("readr")

      name <- sprintf("attachment;charset=UTF-8;filename=%s.tsv", name)
      self$header(
        name = "Content-Disposition",
        value = name
      )
      self$header_content_tsv()

      data <- readr::format_tsv(x = data, ...)

      response(
        body = data,
        header = private$.get_headers(),
        status = private$.get_status()
      )
    },
    #' @details Sends an htmlwidget.
    #'
    #' @param widget Htmlwidget /// Required. \cr
    #'   The widget to send.
    #'
    #' @param ... Key=Value pairs /// Optional. \cr
    #'   Additional arguments passed to [htmlwidgets::saveWidget()].
    #'
    htmlwidget = function(widget, ...) {
      check_installed("htmlwidgets")
      if (!inherits(widget, "htmlwidget")) {
        stop("This is not an htmlwidget", call. = FALSE)
      }

      # save and read
      tmp <- tempfile(fileext = ".html")
      htmlwidgets::saveWidget(widget, tmp, selfcontained = TRUE, ...)
      on.exit(expr = unlink(tmp))

      response(
        body = paste0(read_lines(tmp), "\n", collapse = ""),
        headers = private$.get_headers(),
        status = private$.get_status()
      )
    },
    #' @details Render a markdown file.
    #'
    #' @param file String /// Required. \cr
    #'   Path to the template file.
    #'
    #' @param data Named list /// Optional. \cr
    #'   Data to fill `[% tags %]` with. \cr
    #'   Defaults to `list()`.
    #'
    md = function(file, data = list()) {
      check_installed("commonmark")
      self$render(
        file = file,
        data = data
      )
    },
    #' @details Send a png file
    #'
    #' @param file String /// Required. \cr
    #'   Path to the local file.
    #'
    png = function(file) {
      private$.send_image(file, "png")
    },
    #' @details Send a jpeg file
    #'
    #' @param file String /// Required. \cr
    #'   Path to the local file.
    #'
    jpeg = function(file) {
      private$.send_image(file, "jpeg")
    },
    #' @details Send an image
    #' Similar to `png` and `jpeg` methods but guesses correct method
    #' based on file extension.
    #'
    #' @param file String /// Required. \cr
    #'   Path to the local file.
    #'
    image = function(file) {
      type <- tools::file_ext(file)
      if (!type %in% c("png", "jpeg")) {
        stop("Only accepts .png and .jpeg files")
      }
      private$.send_image(file, type)
    },
    #' @details Ggplot2
    #'
    #' @param plot Ggplot /// Required. \cr
    #'   The ggplot2 plot object to send.
    #'
    #' @param type String /// Optional. \cr
    #'   Type of image to save. Either `"png"` (default) or `"jpeg"`.
    #'
    #' @param ... Key=Value pairs /// Optional. \cr
    #'   Passed to [ggplot2::ggsave()].
    #'
    ggplot2 = function(plot, ..., type = c("png", "jpeg")) {
      assert_that(not_missing(plot))
      check_installed("ggplot2")

      type <- match.arg(type)
      ext <- sprintf(".%s", type)
      temp <- tempfile(fileext = ext)
      ggplot2::ggsave(
        temp,
        plot,
        ...
      )
      private$.send_image(temp, type, clean = TRUE)
    },
    #' @details Print
    print = function() {
      cli::cli_h3("A Response")

      if (!length(private$.headers)) {
        return(invisible())
      }

      cli::cli_h3("Headers")
      cli::cli_ul()

      for (i in seq_along(private$.headers)) {
        cli::cli_li("HEADER {names(private$.headers)[i]}")
        str(private$.headers[[i]])
      }

      cli::cli_end()
    },
    #' @details Add headers to the response.
    #'
    #' @param name String /// Required. \cr
    #'   Name of the header.
    #'
    #' @param value String /// Required. \cr
    #'   Value of the header.
    #'
    #' @return Invisibly returns self.
    header = function(name, value) {
      assert_that(not_missing(name))
      assert_that(not_missing(value))
      private$.headers[[name]] <- value
      invisible(self)
    },
    #' @details Set Content Type to JSON
    #' @return Invisibly returns self.
    header_content_json = function() {
      self$header("Content-Type", content_json())
      invisible(self)
    },
    #' @details Set Content Type to HTML
    #' @return Invisibly returns self.
    header_content_html = function() {
      self$header("Content-Type", content_html())
      invisible(self)
    },
    #' @details Set Content Type to Plain Text
    #' @return Invisibly returns self.
    header_content_plain = function() {
      self$header("Content-Type", content_plain())
      invisible(self)
    },
    #' @details Set Content Type to CSV
    #' @return Invisibly returns self.
    header_content_csv = function() {
      self$header("Content-Type", content_csv())
      invisible(self)
    },
    #' @details Set Content Type to TSV
    #' @return Invisibly returns self.
    header_content_tsv = function() {
      self$header("Content-Type", content_tsv())
      invisible(self)
    },
    #' @details Get headers
    #' Returns the list of headers currently set.
    get_headers = function() {
      private$.headers
    },
    #' @details Get a header
    #' Returns a single header currently, `NULL` if not set.
    #' @param name String /// Required. \cr
    #'   Name of the header to return.
    #'
    get_header = function(name) {
      assert_that(not_missing(name))
      private$.headers[[name]]
    },
    #' @details Set headers
    #' @param headers Named list /// Required. \cr
    #'   The headers to set.
    #'
    set_headers = function(headers) {
      assert_that(not_missing(headers))
      if (!is.list(headers)) {
        stop("`headers` must be a named list")
      }

      private$.headers <- headers
      invisible(self)
    },
    #' @details Add a pre render hook.
    #' Runs before the `render` method.
    #'
    #' @param hook Function /// Required. \cr
    #'   A function that accepts at least 4 arguments:
    #'   - `self`: The `Request` class instance.
    #'   - `content`: File content a vector of character string, content of
    #'     the template.
    #'   - `data`: `list` passed from `render` method.
    #'   - `ext`: File extension of the template file.
    #'
    #' This function is used to add pre-render hooks to the `render`
    #' method. The function should return an object of class
    #' `responsePreHook` as obtained by [pre_hook()].
    #' This is meant to be used by middlewares to, if necessary,
    #' pre-process rendered data.
    #'
    #' Include `...` in your `hook` to ensure it will handle
    #' potential updates to hooks in the future.
    #'
    #' @return Invisible returns self.
    pre_render_hook = function(hook) {
      assert_that(not_missing(hook))
      assert_that(
        is.function(hook),
        msg = "`hook` must be a function"
      )

      assert_that(
        length(formalArgs(hook)) >= 4,
        msg = "`hook` must take at least 4 arguments: `self`, `content`, `data`, and `ext`"
      )

      private$.preHooks <- append(private$.preHooks, hook)
      invisible(self)
    },
    #' @details Post render hook.
    #'
    #' @param hook Function /// Required. \cr
    #'   A function to run after the rendering of HTML. It should accept at
    #'   least 3 arguments:
    #'   - `self`: The `Response` class instance.
    #'   - `content`: File content a vector of character string, content of
    #'     the template.
    #'   - `ext`: File extension of the template file.
    #'
    #' Include `...` in your `hook` to ensure it will handle
    #' potential updates to hooks in the future.
    #'
    #' @return Invisible returns self.
    post_render_hook = function(hook) {
      assert_that(not_missing(hook))
      assert_that(
        is.function(hook),
        msg = "`hook` must be a function"
      )

      assert_that(
        length(formalArgs(hook)) >= 3,
        msg = "`hook` must take 2 arguments: `self`, `content`, and `ext`"
      )

      private$.postHooks <- append(private$.postHooks, hook)
      invisible(self)
    },
    #' @details Set a cookie
    #' Overwrites existing cookie of the same `name`.
    #' @param name String /// Required. \cr
    #'   Name of the cookie.
    #'
    #' @param value String /// Required. \cr
    #'   Value of the cookie.
    #'
    #' @param expires Integer, POSIXct, Date, or String /// Optional. \cr
    #'   Expiry. An integer is taken as the number of seconds from now; a
    #'   `character` string is set as-is and not pre-processed. \cr
    #'   Defaults to the `ambiorix.cookie.expire` option; unset, the cookie
    #'   becomes a session cookie. A session finishes when the client shuts
    #'   down, after which the session cookie is removed.
    #'
    #' @param max_age Integer /// Optional. \cr
    #'   The number of seconds until the cookie expires. A zero or negative
    #'   number expires it immediately. \cr
    #'   Defaults to the `ambiorix.cookie.maxage` option. If both `expires`
    #'   and `max_age` are set, the latter has precedence.
    #'
    #' @param domain String /// Optional. \cr
    #'   The host to which the cookie will be sent. \cr
    #'   Defaults to the `ambiorix.cookie.domain` option; unset, the host of
    #'   the current document URL, not including subdomains.
    #'
    #' @param path String /// Optional. \cr
    #'   The path that must exist in the requested URL for the browser to
    #'   send the Cookie header. \cr
    #'   Defaults to the `ambiorix.cookie.path` option, `"/"`.
    #'
    #' @param secure Logical /// Optional. \cr
    #'   Whether the cookie is sent to the server only when a request is made
    #'   with the https: scheme (except on localhost), and therefore is more
    #'   resistant to man-in-the-middle attacks. \cr
    #'   Defaults to the `ambiorix.cookie.secure` option, `TRUE`.
    #'
    #' @param http_only Logical /// Optional. \cr
    #'   Whether to forbid JavaScript from accessing the cookie, for example
    #'   through the document.cookie property. \cr
    #'   Defaults to the `ambiorix.cookie.httponly` option, `TRUE`.
    #'
    #' @param same_site String /// Optional. \cr
    #'   Whether a cookie is sent with cross-origin requests, providing some
    #'   protection against cross-site request forgery attacks (CSRF). Either
    #'   `"Strict"`, `"Lax"`, or `"None"`. \cr
    #'   Defaults to the `ambiorix.cookie.samesite` option.
    #'
    #' @return Invisibly returns self.
    cookie = function(
      name,
      value,
      expires = getOption("ambiorix.cookie.expire"),
      max_age = getOption("ambiorix.cookie.maxage"),
      domain = getOption("ambiorix.cookie.domain"),
      path = getOption("ambiorix.cookie.path", "/"),
      secure = getOption("ambiorix.cookie.secure", TRUE),
      http_only = getOption("ambiorix.cookie.httponly", TRUE),
      same_site = getOption("ambiorix.cookie.samesite")
    ) {
      assert_that(not_missing(name))
      assert_that(not_missing(value))

      if (length(.globals$cookiePreprocessors) > 0) {
        for (i in seq_along(.globals$cookiePreprocessors)) {
          value <- .globals$cookiePreprocessors[[i]](
            name,
            value,
            expires,
            max_age,
            domain,
            path,
            secure,
            http_only,
            same_site
          )
        }
      }

      private$.cookies[[name]] <- cookie(
        name,
        value,
        expires,
        max_age,
        domain,
        path,
        secure,
        http_only,
        same_site
      )

      invisible(self)
    },
    #' @details Clear a cookie
    #' Clears the value of a cookie.
    #' @param name String /// Required. \cr
    #'   Name of the cookie to clear.
    #'
    #' @return Invisibly returns self.
    clear_cookie = function(name) {
      # cookies with date in the past are removed from the browser
      self$cookie(
        name,
        "",
        expires = Sys.Date() - 365L
      )

      invisible(self)
    }
  ),
  active = list(
    status = function(value) {
      if (missing(value)) {
        return(private$.status)
      }

      value <- as.integer(value)
      is_valid_status <- length(value) == 1L &&
        !is.na(value) &&
        is.integer(value)

      if (!is_valid_status) {
        msg <- paste0("Invalid response status: '", value, "'")
        stop(msg, call. = FALSE)
      }

      private$.status <- value
    },
    headers = function(value) {
      if (missing(value)) {
        return(private$.headers)
      }

      if (!is.list(value)) {
        stop("Must be a `list`")
      }

      private$.headers <- value
    }
  ),
  private = list(
    .status = 200L,
    .cookies = list(),
    .headers = list(),
    .preHooks = list(),
    .postHooks = list(),
    .render_template = function(file, data) {
      file <- normalizePath(file)

      if (!is.null(.globals$renderer)) {
        response <- .globals$renderer(file, data)
        # if the response is NULL we keep going
        if (isTRUE(!is.null(response))) {
          return(response)
        }
      }

      # read and replace tags
      file_content <- read_lines_cached(file)

      # render
      ext <- tools::file_ext(file)

      # handle partials
      # replace brackets so glue::glue_data evals
      file_content <- replace_partials(file_content, get_dir(file))

      if (ext == "html") {
        data <- lapply(data, function(x) {
          if (!inherits(x, "jobj")) {
            return(x)
          }

          as.character(serialise(x))
        })
      }

      # hooks
      if (length(private$.preHooks) > 0) {
        for (i in seq_along(private$.preHooks)) {
          pre_processed <- private$.preHooks[[i]](self, file_content, data, ext)
          if (!is_pre_hook(pre_processed)) {
            message(
              error(),
              "Not a valid return value from pre-hook (ignoring)"
            )
            next
          }

          file_content <- pre_processed$content
          data <- pre_processed$data
        }
      }

      file_content <- render_tags(file_content, data)

      if (ext == "md") {
        file_content <- commonmark::markdown_html(file_content)
      }

      # collapse html
      if (ext == "html" || ext == "md") {
        return(
          private$.run_post_hooks(
            paste0(file_content, collapse = "\n"),
            ext
          )
        )
      }

      # parse R
      private$.run_post_hooks(render_html(file_content), ext)
    },
    .get_status = function(status = NULL) {
      if (is.null(status)) {
        return(private$.status)
      }

      status
    },
    .get_headers = function(headers = NULL) {
      private$.render_cookies()
      heads <- private$.headers

      if (!is.null(headers)) {
        heads <- modifyList(heads, headers)
      }

      if (is.null(heads[["Content-Type"]])) {
        heads <- modifyList(heads, list("Content-Type" = content_html()))
      }

      heads
    },
    .run_post_hooks = function(file_content, ext) {
      if (length(private$.postHooks) == 0) {
        return(file_content)
      }

      for (i in seq_along(private$.postHooks)) {
        content <- private$.postHooks[[i]](self, file_content, ext)

        if (!is.character(content)) {
          message(
            error(),
            "Not a character vector returned from post-hook (ignoring)"
          )
          next
        }

        file_content <- content
      }

      file_content
    },
    .render_cookies = function() {
      if (length(private$.cookies) == 0L) {
        return()
      }

      for (opts in private$.cookies) {
        cookie <- sprintf("%s=%s", opts$name, opts$value)

        if (!is.null(opts$expires)) {
          expires <- convert_cookie_expires(opts$expires)
          cookie <- sprintf("%s; Expires=%s", cookie, expires)
        }

        if (!is.null(opts$max_age)) {
          cookie <- sprintf("%s; Max-Age=%s", cookie, opts$max_age)
        }

        if (!is.null(opts$domain)) {
          cookie <- sprintf("%s; Domain=%s", cookie, opts$domain)
        }

        if (!is.null(opts$path)) {
          cookie <- sprintf("%s; Path=%s", cookie, opts$path)
        }

        if (opts$secure) {
          cookie <- sprintf("%s; Secure", cookie)
        }

        if (opts$http_only) {
          cookie <- sprintf("%s; HttpOnly", cookie)
        }

        if (!is.null(opts$same_site)) {
          cookie <- sprintf("%s; SameSite=%s", cookie, opts$same_site)
        }

        names(cookie) <- "Set-Cookie"

        private$.headers <- append(
          private$.headers,
          as.list(cookie)
        )
      }
    },
    .send_image = function(file, type = c("png", "jpeg"), clean = FALSE) {
      assert_that(not_missing(file))

      if (grepl("http", file)) {
        stop("Must be a local file", call. = FALSE)
      }

      if (clean) {
        on.exit({
          unlink(file)
        })
      }

      type <- match.arg(type)
      type <- sprintf("image/%s", type)

      size <- file.info(file)$size
      con <- file(file, "rb")
      on.exit(
        {
          close(con)
        },
        add = TRUE
      )

      raw <- readBin(con, raw(), size)

      self$header("Content-Length", size)
      self$header("Content-Type", type)
      self$send(raw)
    }
  )
)

#' Convert Cookie Expires
#'
#' Converts the cookie `expires` argument
#' to the expected
#' [Date format](https://developer.mozilla.org/en-US/docs/Web/HTTP/Headers/Date).
#'
#' @param expires Integer, POSIXct, Date, or String /// Required. \cr
#'                Expiry. An integer is taken as the number of seconds from
#'                now; a `character` string is returned as-is.
#'
#' @examples
#' # expires in an hour
#' convert_cookie_expires(60 * 60)
#'
#' # expires tomorrow
#' convert_cookie_expires(Sys.Date() + 1)
#'
#' # expires in 1 minute
#' convert_cookie_expires(Sys.time() + 60)
#'
#' @noRd
#' @keywords internal
convert_cookie_expires <- function(expires) {
  if (is.character(expires)) {
    return(expires)
  }

  if (is.numeric(expires)) {
    expires <- as.POSIXct(Sys.time(), tz = "UTC") + expires
  }

  if (inherits(expires, "Date") || inherits(expires, "POSIXct")) {
    expires <- as.POSIXct(expires, tz = "UTC")
    expires <- format(
      expires,
      "%a, %d %b %Y %H:%M:%S GMT"
    )
  }

  expires
}
