#' Request
#'
#' A request.
#'
#' @field HEADERS Headers from the request.
#' @field HTTP_ACCEPT Content types to accept.
#' @field HTTP_ACCEPT_ENCODING Encoding of the request.
#' @field HTTP_ACCEPT_LANGUAGE Language of the request.
#' @field HTTP_CACHE_CONTROL Directorives for the cache (case-insensitive).
#' @field HTTP_CONNECTION Controls whether the network connection stays open after the current transaction finishes.
#' @field HTTP_COOKIE Cookie data.
#' @field HTTP_HOST Host making the request.
#' @field HTTP_SEC_FETCH_DEST Indicates the request's destination. That is the initiator of the original fetch request, which is where (and how) the fetched data will be used.
#' @field HTTP_SEC_FETCH_MODE Indicates mode of the request.
#' @field HTTP_SEC_FETCH_SITE Indicates the relationship between a request initiator's origin and the origin of the requested resource.
#' @field HTTP_SEC_FETCH_USER Only sent for requests initiated by user activation, and its value will always be `?1`.
#' @field HTTP_UPGRADE_INSECURE_REQUESTS Signals that server supports upgrade.
#' @field HTTP_USER_AGENT User agent.
#' @field SERVER_NAME Name of the server.
#' @field PATH_INFO Path of the request.
#' @field QUERY_STRING Query string of the request.
#' @field REMOTE_ADDR Remote address.
#' @field REMOTE_PORT Remote port.
#' @field REQUEST_METHOD Method of the request, e.g.: `GET`.
#' @field SCRIPT_NAME The initial portion of the request URL's "path" that corresponds to the application object, so that the application knows its virtual "location".  #' @field SERVER_NAME Server name.
#' @field SERVER_PORT Server port
#' @field CONTENT_LENGTH Size of the message body.
#' @field CONTENT_TYPE Type of content of the request.
#' @field HTTP_REFERER Contains an absolute or partial address of the page that makes the request.
#' @field body Request, an environment.
#' @field payload Parsed request body set by OpenAPI validation when
#'   `app$openapi(..., validate = TRUE)`. Defaults to `NULL`.
#' @field query Parsed `QUERY_STRING`, `list`.
#' @field params A `list` of parameters.
#' @field cookie Parsed `HTTP_COOKIE`.
#'
#' @return A Request object.
#' @examples
#' if (interactive()) {
#'   library(ambiorix)
#'
#'   app <- Ambiorix$new()
#'
#'   app$get("/", function(req, res) {
#'     print(req)
#'     res$send("Using {ambiorix}!")
#'   })
#'
#'   app$start()
#' }
#' @export
Request <- R6::R6Class(
  "Request",
  lock_objects = FALSE,
  public = list(
    HEADERS = NULL,
    HTTP_ACCEPT = NULL,
    HTTP_ACCEPT_ENCODING = NULL,
    HTTP_ACCEPT_LANGUAGE = NULL,
    HTTP_CACHE_CONTROL = NULL,
    HTTP_CONNECTION = NULL,
    HTTP_COOKIE = NULL,
    HTTP_HOST = NULL,
    HTTP_SEC_FETCH_DEST = NULL,
    HTTP_SEC_FETCH_MODE = NULL,
    HTTP_SEC_FETCH_SITE = NULL,
    HTTP_SEC_FETCH_USER = NULL,
    HTTP_UPGRADE_INSECURE_REQUESTS = NULL,
    HTTP_USER_AGENT = NULL,
    PATH_INFO = NULL,
    QUERY_STRING = NULL,
    REMOTE_ADDR = NULL,
    REMOTE_PORT = NULL,
    REQUEST_METHOD = NULL,
    SCRIPT_NAME = NULL,
    SERVER_NAME = NULL,
    SERVER_PORT = NULL,
    CONTENT_LENGTH = NULL,
    CONTENT_TYPE = NULL,
    HTTP_REFERER = NULL,
    body = NULL,
    payload = NULL,
    query = list(),
    params = list(),
    cookie = list(),
    #' @details Constructor
    #'
    #' @param req Request /// Required. \cr
    #'   The `mongoose::Request` to wrap.
    #'
    initialize = function(req) {
      headers <- as.list(req@headers)

      self$HEADERS <- headers
      self$HTTP_ACCEPT <- headers[["accept"]]
      self$HTTP_ACCEPT_ENCODING <- headers[["accept-encoding"]]
      self$HTTP_ACCEPT_LANGUAGE <- headers[["accept-language"]]
      self$HTTP_CACHE_CONTROL <- headers[["cache-control"]]
      self$HTTP_CONNECTION <- headers[["connection"]]
      self$HTTP_COOKIE <- headers[["cookie"]]
      self$HTTP_HOST <- headers[["host"]]
      self$HTTP_SEC_FETCH_DEST <- headers[["sec-fetch-dest"]]
      self$HTTP_SEC_FETCH_MODE <- headers[["sec-fetch-mode"]]
      self$HTTP_SEC_FETCH_SITE <- headers[["sec-fetch-site"]]
      self$HTTP_SEC_FETCH_USER <- headers[["sec-fetch-user"]]
      self$HTTP_UPGRADE_INSECURE_REQUESTS <- headers[[
        "upgrade-insecure-requests"
      ]]
      self$HTTP_USER_AGENT <- headers[["user-agent"]]
      self$HTTP_REFERER <- headers[["referer"]]
      self$CONTENT_LENGTH <- headers[["content-length"]]
      self$CONTENT_TYPE <- headers[["content-type"]]
      self$PATH_INFO <- req@path
      self$QUERY_STRING <- if (nzchar(req@query)) {
        paste0("?", req@query)
      } else {
        ""
      }
      self$REMOTE_ADDR <- req@remote_addr
      # a string, like the other fields
      self$REMOTE_PORT <- as.character(req@remote_port)
      self$REQUEST_METHOD <- req@method
      self$SCRIPT_NAME <- ""

      # "host:port", where an IPv6 host is itself full of colons
      host <- headers[["host"]] %||% ""
      port <- regmatches(host, regexpr("(?<=:)[0-9]+$", host, perl = TRUE))
      self$SERVER_NAME <- sub(":[0-9]+$", "", host)
      self$SERVER_PORT <- if (length(port)) port else "80"

      self$body <- req
      self$params <- lapply(req@params, function(value) {
        value <- utils::URLdecode(value)
        Encoding(value) <- "UTF-8"
        value
      })
      self$query <- tryCatch(
        mongoose::parse_query(req),
        error = function(error) {
          stop(
            structure(
              class = c("ambiorix_bad_request", "error", "condition"),
              list(message = "Malformed query string", call = NULL)
            )
          )
        }
      )
      self$cookie <- .globals$cookieParser(self)
    },
    #' @details Print
    print = function() {
      cli::cli_h3("A Request")
      cli::cli_ul()
      cli::cli_li("HEADERS: {.val {self$HEADERS}}")
      cli::cli_li("HTTP_ACCEPT: {.val {self$HTTP_ACCEPT}}")
      cli::cli_li("HTTP_ACCEPT_ENCODING: {.val {self$HTTP_ACCEPT_ENCODING}}")
      cli::cli_li("HTTP_ACCEPT_LANGUAGE: {.val {self$HTTP_ACCEPT_LANGUAGE}}")
      cli::cli_li("HTTP_CACHE_CONTROL: {.val {self$HTTP_CACHE_CONTROL}}")
      cli::cli_li("HTTP_CONNECTION: {.val {self$HTTP_CONNECTION}}")
      cli::cli_li("HTTP_COOKIE: {.val {self$HTTP_COOKIE}}")
      cli::cli_li("HTTP_HOST: {.val {self$HTTP_HOST}}")
      cli::cli_li("HTTP_SEC_FETCH_DEST: {.val {self$HTTP_SEC_FETCH_DEST}}")
      cli::cli_li("HTTP_SEC_FETCH_MODE: {.val {self$HTTP_SEC_FETCH_MODE}}")
      cli::cli_li("HTTP_SEC_FETCH_SITE: {.val {self$HTTP_SEC_FETCH_SITE}}")
      cli::cli_li("HTTP_SEC_FETCH_USER: {.val {self$HTTP_SEC_FETCH_USER}}")
      cli::cli_li(
        "HTTP_UPGRADE_INSECURE_REQUESTS: {.val {self$HTTP_UPGRADE_INSECURE_REQUESTS}}"
      )
      cli::cli_li("HTTP_USER_AGENT: {.val {self$HTTP_USER_AGENT}}")
      cli::cli_li("PATH_INFO: {.val {self$PATH_INFO}}")
      cli::cli_li("QUERY_STRING: {.val {self$QUERY_STRING}}")
      cli::cli_li("REMOTE_ADDR: {.val {self$REMOTE_ADDR}}")
      cli::cli_li("REMOTE_PORT: {.val {self$REMOTE_PORT}}")
      cli::cli_li("REQUEST_METHOD: {.val {self$REQUEST_METHOD}}")
      cli::cli_li("SCRIPT_NAME: {.val {self$SCRIPT_NAME}}")
      cli::cli_li("SERVER_NAME: {.val {self$SERVER_NAME}}")
      cli::cli_li("SERVER_PORT: {.val {self$SERVER_PORT}}")
      cli::cli_li("CONTENT_LENGTH: {.val {self$CONTENT_LENGTH}}")
      cli::cli_li("CONTENT_TYPE: {.val {self$CONTENT_TYPE}}")
      cli::cli_li("HTTP_REFERER: {.val {self$HTTP_REFERER}}")

      if (length(self$params)) {
        cli::cli_li("params: {.val params}")
        str(self$params)
      }

      if (length(self$query)) {
        cli::cli_li("query: {.val query}")
        str(self$query)
      }

      cli::cli_end()
    },
    #' @details Get Header
    #'
    #' @param name String /// Required. \cr
    #'   Name of the header.
    #'
    get_header = function(name) {
      assert_that(not_missing(name))
      self$HEADERS[[name]]
    },
    #' @details Parse Multipart encoded data
    parse_multipart = function() {
      parse_multipart(self)
    },
    #' @details Parse `application/x-www-form-urlencoded` data
    #'
    #' @param ... Key=Value pairs /// Optional. \cr
    #'   Arguments passed to [parse_form_urlencoded()].
    #'
    parse_form_urlencoded = function(...) {
      parse_form_urlencoded(self, ...)
    },
    #' @details Parse JSON encoded data
    #'
    #' @param ... Key=Value pairs /// Optional. \cr
    #'   Arguments passed to [parse_json()].
    #'
    parse_json = function(...) {
      parse_json(self, ...)
    }
  )
)

#' Mock Request
#'
#' Mock a request, used for tests.
#'
#' @param cookie String /// Optional. \cr
#'               Cookie string. \cr
#'               Defaults to `""`.
#'
#' @param query String /// Optional. \cr
#'              Query string. \cr
#'              Defaults to `""`.
#'
#' @param path String /// Optional. \cr
#'             Path string. \cr
#'             Defaults to `"/"`.
#'
#' @param method String /// Optional. \cr
#'               HTTP method. \cr
#'               Defaults to `"GET"`.
#'
#' @param headers Named character vector /// Optional. \cr
#'                Headers to add, or to replace the mocked ones with.
#'
#' @param body String or raw vector /// Optional. \cr
#'             The request body. \cr
#'             Defaults to `raw()`, no body.
#'
#' @examples
#' mockRequest()
#'
#' @return A `Request` object.
#' @export
mockRequest <- function(
  cookie = "",
  query = "",
  path = "/",
  method = "GET",
  headers = character(),
  body = raw()
) {
  mocked <- c(
    accept = "text/html,application/xhtml+xml,application/xml;q=0.9,image/avif,image/webp,image/apng,*/*;q=0.8,application/signed-exchange;v=b3;q=0.9",
    `accept-encoding` = "gzip, deflate, br",
    `accept-language` = "en-US,en;q=0.9",
    connection = "keep-alive",
    host = "localhost:13698",
    `sec-ch-ua` = "\" Not A;Brand\";v=\"99\", \"Chromium\";v=\"99\"",
    `sec-ch-ua-mobile` = "?0",
    `sec-ch-ua-platform` = "\"Linux\"",
    `sec-fetch-dest` = "document",
    `sec-fetch-mode` = "navigate",
    `sec-fetch-site` = "none",
    `sec-fetch-user` = "?1",
    `upgrade-insecure-requests` = "1",
    `user-agent` = "Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/99.0.4844.82 Safari/537.36"
  )

  if (nzchar(cookie)) {
    mocked[["cookie"]] <- cookie
  }
  mocked[tolower(names(headers))] <- headers

  Request$new(
    mongoose::Request(
      method = method,
      path = path,
      query = sub("^\\?", "", query),
      headers = mocked,
      body = if (is.raw(body)) body else charToRaw(body),
      remote_addr = "127.0.0.1",
      remote_port = 44328L
    )
  )
}
