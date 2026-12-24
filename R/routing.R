#' Routing HTTP Methods
#'
#' Register route handlers for HTTP verbs on a [`Routing`] instance.
#'
#' The routing helpers provide a fluent API for attaching handlers to HTTP
#' methods. Each helper shares the same signature and behaviour.
#'
#' ## Supported helpers
#'
#' - `get()`: Respond to HTTP `GET` requests.
#' - `post()`: Respond to HTTP `POST` requests.
#' - `put()`: Respond to HTTP `PUT` requests.
#' - `patch()`: Respond to HTTP `PATCH` requests.
#' - `delete()`: Respond to HTTP `DELETE` requests.
#' - `options()`: Respond to HTTP `OPTIONS` requests.
#' - `all()`: Respond to every method above.
#'
#' ## Path matching
#'
#' Paths are treated as regular expressions; use `:` to define a parameter
#' (e.g. `"/hello/:name"`).
#'
#' - A parameter matches one path segment: `"/users/:res"` matches
#'   `/users/1`, not `/users/2/3`, `/users/1/` or `/users/`.
#' - A path never ends in `/`: a trailing slash in a registered path is
#'   ignored, so `"/users/:res/"` is `"/users/:res"`, and a request with one
#'   is not found.
#' - Exact paths are tried before parameters, whichever router they are on,
#'   so `/users/me` is matched before `/users/:id`.
#' - Regular expression syntax is available for finer control, e.g.
#'   `app$get("/users/.+", ...)` to match across `/` without a parameter, or
#'   `app$get("/file\\.json", ...)` to match a literal dot (an unescaped `.`
#'   matches any character).
#' - To customise how paths are converted to patterns app-wide, see
#'   [as_path_to_pattern()].
#'
#' @param path String /// Required. \cr
#'             Route to listen to, treated as a regular expression; use `:`
#'             to define a parameter (e.g. `"/hello/:name"`). See the
#'             *Path matching* section.
#'
#' @param handler Function /// Required. \cr
#'                A function that accepts the request and response objects
#'                and returns an httpuv response (e.g. [response()]).
#'                Handlers can return the result of helper functions such as
#'                `Response$text()`, `Response$json()`, or the output of any
#'                renderer.
#'
#' @param error Function /// Optional. \cr
#'              A handler invoked if the route raises an error; receives the \cr
#'              request, response, and the error condition. \cr
#'              It answers for everything the route runs, not just `handler`: \cr
#'              a middleware, a parameter middleware, and request validation \cr
#'              with its `on_invalid`. \cr
#'              Defaults to `NULL`, the app's error handler.
#'
#' @param middleware Function or List /// Optional. \cr
#'                   Middleware for this route only: a function that accepts \cr
#'                   the request and the response, or a `list` of such \cr
#'                   functions, run in order. \cr
#'                   It runs after the middleware of the app and of the \cr
#'                   routers, see `use()` in [`Routing`], and before the \cr
#'                   request validation, the parameter middleware and \cr
#'                   `handler`. \cr
#'                   Like any middleware, it may return a response to answer \cr
#'                   the request there, or a promise to pause the rest. \cr
#'                   Defaults to `NULL`, no middleware.
#'
#' @param docs OpenAPI docs /// Optional. \cr
#'             Documentation for the route, created with [openapi_docs()].
#'             When the app enables docs via `app$openapi()`, documented
#'             routes appear in the generated OpenAPI document, and, if
#'             validation is enabled, incoming requests are checked against
#'             the documented schemas before the handler runs. \cr
#'             Path parameters are documented automatically from the route's
#'             `:param` tokens with a string schema; declare them via
#'             [openapi_param()] with `location = "path"` to override that
#'             default. \cr
#'             Defaults to `NULL`, which leaves the route out of the
#'             document entirely.
#'
#' @return The routing object invisibly so calls can be chained.
#'
#' @examples
#' app <- Ambiorix$new(port = 3000L)
#'
#' app$get("/", function(req, res) {
#'   res$text("Hello, world!")
#' })
#'
#' app$post("/echo", function(req, res) {
#'   body <- req$parse_json()
#'   res$json(list(received = body))
#' })
#'
#' app$all("/health", function(req, res) {
#'   res$json(list(status = "ok"))
#' })
#'
#' # middleware for one route
#' authenticate <- function(req, res) {
#'   if (!identical(req$get_header("authorization"), "secret")) {
#'     res$status <- 401L
#'     return(res$text("Unauthorised"))
#'   }
#' }
#'
#' app$get(
#'   "/admin",
#'   function(req, res) {
#'     res$text("Welcome!")
#'   },
#'   middleware = authenticate
#' )
#'
#' app$get(
#'   "/users/:id",
#'   function(req, res) {
#'     res$json(list(id = req$params$id))
#'   },
#'   docs = openapi_docs(
#'     summary = "Get a user by ID",
#'     tags = "users",
#'     responses = list(
#'       openapi_response(200, "The user")
#'     )
#'   )
#' )
#'
#' if (interactive()) {
#'   app$start()
#' }
#'
#' @seealso [`Routing`], [openapi_docs()]
#'
#' @name routing-http-methods
NULL

#' Core Routing Class
#'
#' Core routing class.
#' Do not use directly, see [Ambiorix], and [Router].
#'
#' @field error Function /// Optional. \cr
#'              Error handler, see `set_error()`. \cr
#'              Must be a function that accepts the request, the response, \cr
#'              and the error. \cr
#'              On a router, `NULL` (the default) uses the handler of the \cr
#'              router it is mounted on, or the app's.
#' @field get Register a route handler for HTTP GET requests. See
#'   [routing-http-methods].
#' @field put Register a route handler for HTTP PUT requests. See
#'   [routing-http-methods].
#' @field patch Register a route handler for HTTP PATCH requests. See
#'   [routing-http-methods].
#' @field delete Register a route handler for HTTP DELETE requests. See
#'   [routing-http-methods].
#' @field post Register a route handler for HTTP POST requests. See
#'   [routing-http-methods].
#' @field options Register a route handler for HTTP OPTIONS requests. See
#'   [routing-http-methods].
#' @field all Register a route handler that responds to every HTTP verb used by
#'   Ambiorix. See [routing-http-methods].
#' @field basepath Basepath, read-only.
#' @field websocket Websocket handler.
#' @section HTTP methods:
#' See [routing-http-methods] for the full argument reference. The routing
#' instance exposes helpers for common HTTP verbs; they are registered when the
#' object is initialised and share the same signature.
#'
#' - `get()`, `put()`, `patch()`, `delete()`, `post()`, `options()` register a
#'   handler for the single corresponding HTTP verb; see
#'   [routing-http-methods].
#' - `all()` registers a handler that responds to `GET`, `POST`, `PUT`,
#'   `DELETE`, and `PATCH`; see [routing-http-methods].
#'
#' @return A Routing object.
#' @seealso [routing-http-methods]
#' @keywords export
Routing <- R6::R6Class(
  "Routing",
  public = list(
    get = NULL,
    put = NULL,
    patch = NULL,
    delete = NULL,
    post = NULL,
    options = NULL,
    all = NULL,
    #' @details Initialise
    #'
    #' @param path String /// Optional. \cr
    #'   Prefix path. \cr
    #'   Defaults to `""`, no prefix.
    #'
    initialize = function(path = "") {
      private$.basepath <- path
      private$.is_router <- path != ""
      private$.register_http_methods()
    },
    #' @details Sets the error handler.
    #'
    #' It answers an error raised by any route of this router, or of a
    #' router mounted on it, that has no `error` handler of its own. A
    #' router without one falls back to the router it is mounted on, and
    #' in the end to the app's.
    #'
    #' @param handler Function /// Required. \cr
    #'   A function that accepts a request, a response, and an error object.
    #'
    #' @examples
    #' # my custom error handler:
    #' error_handler <- function(req, res, error) {
    #'   if (!is.null(error)) {
    #'     error_msg <- conditionMessage(error)
    #'     cli::cli_alert_danger("Error: {error_msg}")
    #'   }
    #'   response <- list(
    #'     code = 500L,
    #'     msg = "Uhhmmm... Looks like there's an error from our side :("
    #'   )
    #'   res$
    #'     set_status(500L)$
    #'     json(response)
    #' }
    #'
    #' # handler for GET at /whoami:
    #' whoami <- function(req, res) {
    #'   # simulate error (object 'Pikachu' is not defined)
    #'   print(Pikachu)
    #' }
    #'
    #' app <- Ambiorix$
    #'   new()$
    #'   set_error(error_handler)$
    #'   get("/whoami", whoami)
    #'
    #' if (interactive()) {
    #'   app$start(open = FALSE)
    #' }
    set_error = function(handler) {
      assert_that(not_missing(handler))
      assert_that(is_error_handler(handler))
      self$error <- handler
      invisible(self)
    },
    #' @details Add a parameter middleware
    #'
    #' It runs for every route under this router's basepath whose path has
    #' a `:name` parameter, scoped like middleware, see `use()`. It runs after the
    #' middleware and the request validation, see `app$openapi()`, so
    #' `value` is the validated value when the route is documented, and
    #' right before the handler. A `forward()` runs it again for the next
    #' matching route. Return a response to answer the request there.
    #'
    #' Return a promise to do slow work without blocking the server, as in
    #' a middleware, see `use()`: the handler waits for it.
    #'
    #' @param name Character vector /// Required. \cr
    #'   Name(s) of the parameter.
    #'
    #' @param handler Function /// Required. \cr
    #'   A function that accepts the request, response, parameter value, and
    #'   the parameter name.
    #'
    #' @examples
    #' app <- Ambiorix$new()
    #'
    #' app$get("/", function(req,res){
    #'  res$send("Hello!")
    #' })
    #'
    #' app$param("person", function(req, res, value, name){
    #'  if(value == "notWanted"){
    #'   res$status <- 403L
    #'   res$send("This is the end.")
    #'  }
    #'
    #'  # continue processing the request...
    #' })
    #'
    #' app$get("/hi/:person", function(req,res){
    #'  res$sendf("Hi! %s", req$params$person)
    #' })
    #' app$get("/info/:person", function(req,res){
    #'  res$sendf("Here is all your info, %s", req$params$person)
    #' })
    #' if(interactive())
    #'  app$start()
    param = function(name, handler) {
      assert_that(not_missing(handler))
      assert_that(is_param_handler(handler))
      p <- lapply(name, function(s) {
        list(
          handler = handler,
          params = s
        )
      })
      private$.params <- append(private$.params, p)
      invisible(self)
    },
    #' @details Receive Websocket Message
    #'
    #' @param name String /// Required. \cr
    #'   Name of the message.
    #'
    #' @param handler Function /// Required. \cr
    #'   A function to run when the message is received. Its first argument
    #'   is the message, parsed the way `req$parse_json()` parses a request
    #'   body, see [parse_json()]; the second, if it takes one, is the
    #'   [Websocket] to answer on.
    #'
    #' @examples
    #' app <- Ambiorix$new()
    #'
    #' app$get("/", function(req, res){
    #'  res$send("Using {ambiorix}!")
    #' })
    #'
    #' app$receive("hello", function(msg, ws){
    #'  print(msg) # print msg received
    #'
    #'  # send a message back
    #'  ws$send("hello", "Hello back! (sent from R)")
    #' })
    #'
    #' if(interactive())
    #'  app$start()
    receive = function(name, handler) {
      private$.receivers <- append(
        private$.receivers,
        list(WebsocketHandler$new(name, handler))
      )

      invisible(self)
    },
    #' @details Format as a tree: the middleware, the parameter middleware,
    #' the static directories, the routes, the websocket receivers, then the
    #' mounted routers, each a tree of its own.
    #'
    #' Paths are full paths, the basepaths of the routers above included;
    #' the part a route takes from its router is dimmed. The notes of a
    #' line start at one column: a route's own middleware in brackets,
    #' `docs` when it is documented and `error handler` when it has its
    #' own, the directory of a static path, and `no routes` for a router
    #' without any.
    #'
    #' @param parent String /// Optional. \cr
    #'               Parent path. \cr
    #'               Defaults to `""`.
    #'
    #' @param align Logical /// Optional. \cr
    #'              Whether to start the notes of every line at one
    #'              column. `FALSE` leaves a tab before them, for a
    #'              router formatted as part of the tree it is mounted
    #'              on. \cr
    #'              Defaults to `TRUE`.
    #'
    #' @return A character vector, one line each.
    #'
    format = function(parent = "", align = TRUE) {
      path <- paste0(parent, private$.basepath)
      kind <- function(x) cli::style_dim(formatC(x, width = -9L))

      items <- c(
        paste0(
          rep(kind("use"), length(private$.middleware)),
          vapply(private$.middleware, format, character(1))
        ),
        paste0(
          rep(kind("param"), length(private$.params)),
          vapply(
            private$.params,
            function(param) cli::col_yellow(paste0(":", param$params)),
            character(1)
          )
        ),
        paste0(
          rep(kind("static"), length(private$.static)),
          sub("^/*", "/", names(private$.static)),
          rep(
            paste0("\t", cli::style_dim(cli::symbol$arrow_right), " "),
            length(private$.static)
          ),
          sub("/*$", "/", unlist(private$.static))
        ),
        vapply(
          private$.routes,
          function(route) {
            route <- route$clone()$compile(parent)
            route$basepath <- normalise_path(path)
            route$format()
          },
          character(1)
        ),
        paste0(
          rep(kind("receive"), length(private$.receivers)),
          vapply(private$.receivers, format, character(1))
        )
      )

      children <- c(
        as.list(items),
        lapply(private$.routers, function(router) {
          lines <- router$format(path, align = FALSE)
          lines[[1]] <- paste0(
            kind("router"),
            lines[[1]],
            if (!length(router$get_routes())) {
              paste0("\t", cli::style_dim("no routes"))
            }
          )
          lines
        })
      )

      branch <- c("|- ", "\\- ", "|  ")
      if (cli::is_utf8_output()) {
        branch <- c("\u251c\u2500 ", "\u2570\u2500 ", "\u2502  ")
      }
      branch <- cli::style_dim(branch)

      lines <- lapply(seq_along(children), function(i) {
        last <- i == length(children)
        paste0(
          c(
            branch[[1L + last]],
            rep(if (last) "   " else branch[[3]], length(children[[i]]) - 1L)
          ),
          children[[i]]
        )
      })

      root <- normalise_path(path)
      lines <- c(
        cli::style_bold(if (nzchar(root)) root else "/"),
        unlist(lines)
      )

      if (!align) {
        return(lines)
      }

      # the notes of a line come after a tab: start them all at one column
      noted <- grepl("\t", lines, fixed = TRUE)
      left <- sub("\t.*$", "", lines[noted])
      width <- cli::ansi_nchar(left, type = "width")
      lines[noted] <- paste0(
        left,
        strrep(" ", max(width, 0L) - width + 2L),
        sub("^[^\t]*\t", "", lines[noted])
      )
      lines
    },
    #' @details Print as a tree, see `format()`, under a line with the
    #' number of routes and middleware, those of the mounted routers
    #' included.
    print = function() {
      n_routes <- length(self$get_routes())
      n_middleware <- length(self$get_middleware())

      kind <- if (private$.is_router) "router" else "web server"

      cli::cli_verbatim(
        paste0(
          cli::style_bold(paste("Ambiorix", kind)),
          "  ",
          cli::pluralize("{n_routes} route{?s}, {n_middleware} middleware")
        ),
        self$format()
      )
      invisible(self)
    },
    #' @details Engine to use for rendering templates.
    #'
    #' @param engine Function /// Required. \cr
    #'   The engine to render templates with.
    #'
    engine = function(engine) {
      if (!inherits(engine, "renderer")) {
        engine <- as_renderer(engine)
      }

      if (private$.is_router) {
        log_error(
          "Cannot pass renderer to `Router`, only to `Ambiorix`"
        )
        return(invisible(self))
      }

      .globals$renderer <- engine
      invisible(self)
    },
    #' @details Use a router or middleware
    #'
    #' @param use Router, Function, or List /// Required. \cr
    #'   Either a router as returned by [Router], a function to use as
    #'   middleware, or a `list` of functions. \cr
    #'   If a function is passed, it must accept two arguments (the request,
    #'   and the response).
    #'
    #' Middleware runs when a route matches the request, before the request
    #' validation and the handler. Middleware of the app runs for every
    #' route. Middleware of a router runs for the routes under its basepath,
    #' whichever router registered them: two routers mounted at `/api` share
    #' their middleware, which also runs for the routes of a router at
    #' `/api/public`. A router with an empty basepath is at the root, like
    #' the app. For a single route, pass `middleware` when registering it,
    #' see [routing-http-methods].
    #'
    #' _Middleware may but does not have to return a response, unlike other methods such as `get`_
    #' Note that multiple routers and middlewares can be used.
    #'
    #' A middleware may return a promise, a `Future` or a `mirai` to do slow
    #' work, e.g. a database lookup, without blocking the server: the rest
    #' of the chain, i.e. the remaining middleware, the request validation,
    #' the parameter middleware and the handler, waits for it, while other
    #' requests are answered. A promise that resolves to a response answers
    #' the request there; one that rejects is answered by the error handler,
    #' see `set_error()`. \cr
    #' The work runs in another R process, on a copy of `req` and `res`:
    #' what is set on them there is lost. Return the value from the worker
    #' and set it on `req` in the main process, as below.
    #'
    #' @examples
    #' app <- Ambiorix$new()
    #'
    #' # synchronous: runs for every route
    #' app$use(function(req, res) {
    #'   req$started <- Sys.time()
    #' })
    #'
    #' # asynchronous: the handler runs once the user is found
    #' find_user <- function(token) {
    #'   Sys.sleep(2)
    #'   if (identical(token, "secret")) list(name = "Jane")
    #' }
    #'
    #' app$use(function(req, res) {
    #'   token <- req$get_header("authorization")
    #'
    #'   promises::then(
    #'     # in a worker: `req` and `res` are copies in here
    #'     promise = future::future(find_user(token)),
    #'     # in the main process, once the worker is done
    #'     onFulfilled = function(user) {
    #'       if (is.null(user)) {
    #'         res$status <- 401L
    #'         return(res$send("Unauthorised"))
    #'       }
    #'
    #'       req$user <- user
    #'     }
    #'   )
    #' })
    #'
    #' app$get("/", function(req, res) {
    #'   res$sendf("Hello, %s!", req$user$name)
    #' })
    #'
    #' if (interactive()) {
    #'   future::plan(future::multisession)
    #'   app$start()
    #' }
    use = function(use) {
      assert_that(not_missing(use))
      private$.use(use, substitute(use))
      invisible(self)
    },
    #' @details Get the routes, compiled from their full path: the
    #' basepaths of the routers they are mounted under included.
    #'
    #' @param parent String /// Optional. \cr
    #'               Parent path. \cr
    #'               Defaults to `""`.
    #'
    get_routes = function(parent = "") {
      routes <- lapply(
        private$.routes,
        function(route) {
          # a copy per mount: a router mounted twice compiles to two paths
          route <- route$clone()$compile(parent)
          route$basepath <- normalise_path(
            paste0(parent, private$.basepath)
          )
          route
        }
      )

      parent <- paste0(parent, private$.basepath)

      for (router in private$.routers) {
        routes <- append(routes, router$get_routes(parent))
      }

      # a route without its own error handler takes the nearest router's,
      # then the app's: each level fills what the levels below left empty
      routes <- lapply(routes, function(route) {
        route$error <- route$error %||% self$error
        route
      })

      # fewer parameters is more specific, across every router: `/users/me`
      # is tried before `/users/:id`, and that before `/:kind/:id`
      n_params <- vapply(
        routes,
        function(route) length(route$params),
        integer(1)
      )
      nchars <- vapply(
        routes,
        function(route) nchar(route$pattern),
        integer(1)
      )
      routes[order(n_params, -nchars)]
    },
    #' @details Get the parameter middlewares
    #'
    #' @param params List /// Optional. \cr
    #'   Existing list of parameter middlewares. \cr
    #'   Defaults to `list()`.
    #'
    #' @param parent String /// Optional. \cr
    #'   Parent path. \cr
    #'   Defaults to `""`.
    #'
    get_params = function(params = list(), parent = "") {
      params <- append(
        params,
        lapply(
          private$.params,
          function(fn) {
            attr(fn, "basepath") <- normalise_path(
              paste0(parent, private$.basepath)
            )
            return(fn)
          }
        )
      )

      if (!length(private$.routers)) {
        return(params)
      }

      parent <- paste0(parent, private$.basepath)

      for (router in private$.routers) {
        params <- router$get_params(params, parent)
      }

      return(params)
    },
    #' @details Get the websocket receivers
    #'
    #' @param receivers List /// Optional. \cr
    #'   Existing list of receivers. \cr
    #'   Defaults to `list()`.
    #'
    get_receivers = function(receivers = list()) {
      receivers <- append(receivers, private$.receivers)

      if (!length(private$.routers)) {
        return(receivers)
      }

      for (router in private$.routers) {
        receivers <- router$get_receivers(receivers)
      }

      return(receivers)
    },
    #' @details Get the middleware
    #'
    #' @param middlewares List /// Optional. \cr
    #'   Existing list of middlewares. \cr
    #'   Defaults to `list()`.
    #'
    #' @param parent String /// Optional. \cr
    #'   Parent path. \cr
    #'   Defaults to `""`.
    #'
    get_middleware = function(middlewares = list(), parent = "") {
      middlewares <- append(
        middlewares,
        lapply(
          private$.middleware,
          function(fn) {
            attr(fn, "basepath") <- normalise_path(
              paste0(parent, private$.basepath)
            )
            return(fn)
          }
        )
      )

      if (!length(private$.routers)) {
        return(middlewares)
      }

      parent <- paste0(parent, private$.basepath)

      for (router in private$.routers) {
        middlewares <- router$get_middleware(middlewares, parent)
      }

      return(middlewares)
    }
  ),
  active = list(
    error = function(handler) {
      if (missing(handler)) {
        return(private$.error)
      }

      # `NULL` on a router: fall back to the router it is mounted on
      unset <- is.null(handler) && private$.is_router

      if (!unset && !is_error_handler(handler)) {
        stop(
          "`error` must be a function that accepts: `req`, `res` and `error`",
          call. = FALSE
        )
      }

      private$.error <- handler
    },
    basepath = function(path) {
      if (!missing(path)) {
        private$.basepath <- path
        return(path)
      }

      invisible(private$.basepath)
    },
    websocket = function(ws) {
      if (missing(ws) && !is.null(private$.wss_custom)) {
        return(private$.wss_custom)
      }

      if (missing(ws) && is.null(private$.wss_custom)) {
        return(private$.wss)
      }

      private$.wss_custom <- ws
      invisible(self)
    }
  ),
  private = list(
    .basepath = "/",
    .error = NULL,
    .is_router = FALSE,
    .routes = list(),
    .static = list(),
    .receivers = list(),
    .middleware = list(),
    .params = list(),
    .is_running = FALSE,
    .wss_custom = NULL,
    .routers = list(),
    # what `start()` compiled from the routing tree: what the dispatcher reads
    .compiled = NULL,
    # Validate a Request Against Its Route's Documentation
    #
    # Runs before the handler. Returns a response listing what is wrong when
    # the request does not match the route's documentation, and `NULL`
    # otherwise, which lets the caller treat "no response" as "carry on".
    #
    # A no-op for a route registered without `docs`, or with validation off.
    # Validation is on for every documented route once `app$openapi()` is
    # called; `openapi_docs(validate =)` overrides that per route, in either
    # direction.
    #
    # The `.openapi_*` fields live on `Ambiorix`, not here: a `Router` is
    # validated by the app it is mounted on, so they are read through `%||%`
    # fallbacks and are absent on a standalone `Router`.
    .validate_request = function(request, res, route) {
      if (is.null(route$docs) || !is_openapi_docs(route$docs)) {
        return(NULL)
      }

      # `openapi_docs(validate =)` overrides the app wide setting
      enabled <- route$docs$validate %||% private$.openapi_validate %||% FALSE

      if (!isTRUE(enabled)) {
        return(NULL)
      }

      details <- openapi_validate_request(
        request = request,
        docs = route$docs,
        schemas = private$.openapi_schemas %||% list(),
        path = route$full_path
      )

      if (!length(details)) {
        return(NULL)
      }

      on_invalid <- private$.openapi_on_invalid %||% openapi_invalid_response

      # an invalid request never reaches the handler
      on_invalid(request, res, details) %response%
        openapi_invalid_response(request, res, details)
    },
    # `expr` is the expression `use` was passed as: it labels a middleware
    .use = function(use, expr) {
      # recurse through items
      if (is.list(use)) {
        for (i in seq_along(use)) {
          private$.use(use[[i]], list_item_expr(expr, i))
        }
      }

      # mount router
      if (inherits(use, "Router")) {
        private$.routers <- append(private$.routers, use)
      }

      if (inherits(use, "renderer")) {
        .Deprecated(
          "engine",
          package = "ambiorix",
          msg = "Use `engine` instead of `use` for custom renderers."
        )
        return(self$engine(use))
      }

      if (is_cookie_parser(use) && private$.is_router) {
        log_error(
          "Cannot pass cookie parser to `Router`, only to `Ambiorix`"
        )
        return(invisible(self))
      }

      if (is_path_to_pattern(use) && private$.is_router) {
        log_error(
          "Cannot pass path to pattern converter to `Router`, only to `Ambiorix`"
        )
        return(invisible(self))
      }

      if (is_cookie_parser(use)) {
        .globals$cookieParser <- use
        return(invisible(self))
      }

      if (is_path_to_pattern(use)) {
        .globals$pathToPattern <- use
        return(invisible(self))
      }

      if (is_cookie_preprocessor(use) && private$.is_router) {
        log_error(
          "Cannot pass cookie preprocessor to `Router`, only to `Ambiorix`"
        )
        return(invisible(self))
      }

      if (is_cookie_preprocessor(use)) {
        .globals$cookiePreprocessors <- append(
          .globals$cookiePreprocessors,
          use
        )
        return(invisible(self))
      }

      # pass middleware
      if (is.function(use)) {
        assert_that(is_handler(use))
        private$.middleware <- append(
          private$.middleware,
          list(as_middleware(use, expr))
        )
        return(invisible(self))
      }

      invisible(self)
    },
    .register_http_methods = function() {
      http_methods <- list(
        get = "GET",
        put = "PUT",
        patch = "PATCH",
        delete = "DELETE",
        post = "POST",
        options = "OPTIONS",
        all = c("GET", "POST", "PUT", "DELETE", "PATCH")
      )

      Map(
        f = function(name, value) {
          self[[name]] <- function(
            path,
            handler,
            error = NULL,
            middleware = NULL,
            docs = NULL
          ) {
            assert_that(valid_path(path))
            assert_that(not_missing(handler))
            assert_that(is_handler(handler))
            assert_that(is.null(docs) || is_openapi_docs(docs))
            if (!is.null(error) && !is_error_handler(error)) {
              stop(
                "`error` must be a function that accepts: `req`, `res` and `error`",
                call. = FALSE
              )
            }

            expr <- substitute(middleware)

            if (is.function(middleware)) {
              middleware <- list(middleware)
              expr <- call("list", expr)
            }
            assert_that(
              is.list(middleware) || is.null(middleware),
              all(
                vapply(
                  X = middleware,
                  FUN = is_handler,
                  FUN.VALUE = logical(1)
                )
              ),
              msg = paste(
                "`middleware` must be a function that accepts `req` and `res`,",
                "or a list of such functions"
              )
            )

            route <- Route$new(
              path = private$.make_path(path),
              method = value,
              handler = handler,
              error = error,
              middleware = lapply(
                seq_along(middleware),
                function(i) {
                  as_middleware(middleware[[i]], list_item_expr(expr, i))
                }
              ),
              docs = docs
            )
            private$.routes <- append(private$.routes, list(route))

            invisible(self)
          }
        },
        name = names(http_methods),
        value = unname(http_methods)
      )

      invisible(self)
    },
    .call = function(req) {
      start <- proc.time()[["elapsed"]]

      log_request <- function(response) {
        response <- response %response%
          response("Must return a response", status = 206L)

        log_event(
          if (response$status >= 500L) {
            "ERROR"
          } else if (response$status >= 400L) {
            "WARN"
          } else {
            "INFO"
          },
          "request",
          list(
            method = req$REQUEST_METHOD,
            path = req$PATH_INFO,
            status = response$status,
            duration_ms = as.integer(
              round((proc.time()[["elapsed"]] - start) * 1000)
            )
          )
        )

        response
      }

      response <- private$.dispatch(Request$new(req), Response$new(), 1L)

      if (promises::is.promise(response)) {
        return(
          promises::then(
            response,
            onFulfilled = log_request,
            onRejected = function(error) {
              log_error(
                "Request error",
                method = req$REQUEST_METHOD,
                path = req$PATH_INFO,
                error = conditionMessage(error)
              )
              log_request(response_500())
            }
          )
        )
      }

      log_request(response)
    },
    # answer with the first matching route at or after `from`; a `forward()`
    # moves on to the next one
    .dispatch = function(request, res, from) {
      routes <- private$.compiled$routes

      for (i in seq_along(routes)) {
        if (
          i < from ||
            !grepl(routes[[i]]$pattern, request$PATH_INFO) ||
            !request$REQUEST_METHOD %in% routes[[i]]$method
        ) {
          next
        }

        response <- private$.run(request, res, routes[[i]], 1L)

        if (promises::is.promise(response)) {
          return(
            promises::then(
              promise = response,
              onFulfilled = function(response) {
                if (is_forward(response)) {
                  return(private$.dispatch(request, res, i + 1L))
                }

                response %response%
                  response("Must return a response", status = 206L)
              }
            )
          )
        }

        if (is_forward(response)) {
          next
        }

        # if not a response return something that is
        return(
          response %response%
            response("Must return a response", status = 206L)
        )
      }

      self$not_found(request, res)
    },
    # run the steps of a route from step `from`: the middleware, the route's
    # own middleware, the request validation, the parameter middleware, then
    # the handler. A step that returns a promise pauses the rest until it
    # resolves.
    .run = function(request, res, route, from) {
      middleware <- private$.compiled$middleware
      params <- private$.compiled$params
      basepath <- route$basepath
      n_mid <- length(middleware)
      n_before <- n_mid + length(route$middleware)
      last <- n_before + length(params) + 2L

      under_router <- function(x) {
        mid_basepath <- attr(x, "basepath")
        identical(basepath, mid_basepath) ||
          startsWith(basepath, paste0(mid_basepath, "/"))
      }

      for (k in from:last) {
        out <- tryCatch(
          {
            if (k == 1L) {
              request$params <- set_params(request$PATH_INFO, route)
            }

            if (k <= n_mid) {
              if (under_router(middleware[[k]])) {
                middleware[[k]](request, res)
              }
            } else if (k <= n_before) {
              route$middleware[[k - n_mid]](request, res)
            } else if (k == n_before + 1L) {
              # after the middleware, so that e.g. authentication runs first
              private$.validate_request(request, res, route)
            } else if (k < last) {
              param <- params[[k - n_before - 1L]]
              value <- request$params[[param$params]]

              if (under_router(param) && !is.null(value)) {
                param$handler(request, res, value, param$params)
              }
            } else {
              route$handler(request, res)
            }
          },
          error = function(error) {
            error
          }
        )

        if (inherits(out, "error")) {
          log_error(
            "Request error",
            method = request$REQUEST_METHOD,
            path = request$PATH_INFO,
            error = conditionMessage(out)
          )

          return(route$error(request, res, out))
        }

        if (inherits(x = out, what = c("promise", "Future", "mirai"))) {
          return(
            promises::then(
              out,
              onFulfilled = function(value) {
                if (k == last || is_response(value)) {
                  return(value)
                }

                private$.run(request, res, route, k + 1L)
              },
              onRejected = function(error) {
                log_error(
                  "Request error",
                  method = request$REQUEST_METHOD,
                  path = request$PATH_INFO,
                  error = conditionMessage(error)
                )

                route$error(request, res, error)
              }
            )
          )
        }

        if (k == last || is_response(out)) {
          return(out)
        }
      }
    },
    .wss = function(ws) {
      .globals$wsc <- append(.globals$wsc, Websocket$new(ws))

      # receive
      ws$onMessage(function(binary, message) {
        # don't run if no receiver
        if (length(private$.compiled$receivers) == 0) {
          return(NULL)
        }

        # a text frame is a string, a binary frame is raw. the parser
        # takes raw, so a message reads the way a request body does
        if (is.character(message)) {
          message <- charToRaw(message)
        }

        message <- get_json_parser()(message)

        for (i in seq_along(private$.compiled$receivers)) {
          if (private$.compiled$receivers[[i]]$is_handler(message)) {
            log_info("Websocket message", name = message$name)
            return(private$.compiled$receivers[[i]]$receive(message, ws))
          }
        }
      })
    },
    .make_path = function(path) {
      paste0(private$.basepath, path)
    }
  )
)
