#' Create an Ambiorix `_server.yml` file
#'
#' Create a deployment settings file for the `_server.yml` standard. The
#' referenced R file must create an Ambiorix server in an object named `app`;
#' it should not call `app$start()` itself. Ambiorix reads the `engine` and
#' `app` scalar fields; paths may be plain or single-quoted YAML scalars.
#'
#' @param path Path where the settings file will be written.
#' @param app Path to the R file that creates the Ambiorix app. Relative paths
#'   are resolved relative to `path` when the server is launched.
#' @param overwrite Whether to replace an existing settings file.
#'
#' @return Invisibly returns the path to the created file.
#' @export
#'
#' @examples
#' settings <- tempfile(fileext = ".yml")
#' create_server_yml(settings)
#' unlink(settings)
create_server_yml <- function(
  path = "_server.yml",
  app = "app.R",
  overwrite = FALSE
) {
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)) {
    stop("`path` must be a non-empty string", call. = FALSE)
  }
  if (!is.character(app) || length(app) != 1L || is.na(app) || !nzchar(app)) {
    stop("`app` must be a non-empty string", call. = FALSE)
  }
  if (grepl("[\r\n]", app)) {
    stop("`app` must be a single-line path", call. = FALSE)
  }
  if (!is.logical(overwrite) || length(overwrite) != 1L || is.na(overwrite)) {
    stop("`overwrite` must be TRUE or FALSE", call. = FALSE)
  }
  if (file.exists(path) && !overwrite) {
    stop("Settings file already exists: ", path, call. = FALSE)
  }
  if (!dir.exists(dirname(path))) {
    stop("Settings directory does not exist: ", dirname(path), call. = FALSE)
  }

  app_yaml <- paste0("'", gsub("'", "''", app, fixed = TRUE), "'")
  writeLines(c("engine: ambiorix", paste0("app: ", app_yaml)), path)

  invisible(path)
}

#' Launch an Ambiorix app from `_server.yml`
#'
#' Internal entry point used by deployment services that implement the
#' `_server.yml` standard.
#'
#' @param settings Path to the `_server.yml` file.
#' @param host Host address supplied by the deployment service.
#' @param port Port supplied by the deployment service.
#' @param ... Unused additional arguments.
#' @noRd
launch_server <- function(settings, host = NULL, port = NULL, ...) {
  if (!is.character(settings) || length(settings) != 1L || is.na(settings) || !nzchar(settings)) {
    stop("`settings` must be a path to an _server.yml file", call. = FALSE)
  }
  if (!file.exists(settings)) {
    stop("Settings file does not exist: ", settings, call. = FALSE)
  }

  settings <- normalizePath(settings, winslash = "/")
  lines <- readLines(settings, warn = FALSE)
  lines <- lines[!grepl("^[[:space:]]*(#|$)", lines)]
  lines <- lines[!grepl("^[[:space:]]*---([[:space:]]*(#.*)?)?$", lines)]

  # The first mapping key establishes the root indentation. Ignore keys at
  # greater indentation so nested user settings cannot shadow `engine` or
  # `app` at the deployment settings' top level.
  root_indent <- NULL
  for (line in lines) {
    uncommented <- .strip_server_comment(line)
    if (!grepl("^[ ]*[^[:space:]#][^:]*:", uncommented)) {
      next
    }
    root_indent <- nchar(sub("^([ ]*).*", "\\1", line))
    break
  }
  if (is.null(root_indent)) {
    stop("`_server.yml` must contain a YAML mapping", call. = FALSE)
  }

  fields <- list()
  for (line in lines) {
    uncommented <- .strip_server_comment(line)
    indent <- nchar(sub("^([ ]*).*", "\\1", uncommented))
    if (indent != root_indent) {
      next
    }

    body <- substring(uncommented, indent + 1L)
    match <- regexec("^([^:]+):[[:space:]]*(.*)$", body)
    parts <- regmatches(body, match)[[1L]]
    if (length(parts) != 3L) {
      next
    }
    key <- trimws(parts[[2L]])
    value <- trimws(parts[[3L]])
    if (key %in% c("engine", "app")) {
      if (!is.null(fields[[key]])) {
        stop("`_server.yml` contains duplicate `", key, "` fields", call. = FALSE)
      }
      fields[[key]] <- value
    }
  }

  engine <- .parse_server_scalar(fields$engine, "engine")
  if (!identical(engine, "ambiorix")) {
    stop("`_server.yml` must set `engine: ambiorix`", call. = FALSE)
  }
  app_file <- .parse_server_scalar(fields$app, "app")
  if (is.null(app_file) || !nzchar(app_file)) {
    stop("`_server.yml` must set `app` to an R file", call. = FALSE)
  }

  if (!grepl("^(~|/|[A-Za-z]:[/\\\\])", app_file)) {
    app_file <- file.path(dirname(settings), app_file)
  }
  if (!file.exists(app_file)) {
    stop("App file does not exist: ", app_file, call. = FALSE)
  }
  app_file <- normalizePath(app_file, winslash = "/")

  app_env <- new.env(parent = globalenv())
  sys.source(app_file, envir = app_env)
  if (!exists("app", envir = app_env, inherits = FALSE)) {
    stop("App file must create an object named `app`", call. = FALSE)
  }

  app <- get("app", envir = app_env, inherits = FALSE)
  if (!inherits(app, "Ambiorix")) {
    stop("Object `app` must be an Ambiorix server", call. = FALSE)
  }

  app$start(host = host, port = port, open = FALSE)
}

.parse_server_scalar <- function(value, key) {
  if (is.null(value)) {
    return(NULL)
  }

  value <- trimws(value)
  if (startsWith(value, "'")) {
    if (nchar(value) < 2L || !endsWith(value, "'")) {
      stop("`", key, "` must be a valid single-quoted scalar", call. = FALSE)
    }
    value <- substr(value, 2L, nchar(value) - 1L)
    return(gsub("''", "'", value, fixed = TRUE))
  }
  if (startsWith(value, '"')) {
    stop("Use a plain or single-quoted value for `", key, "`", call. = FALSE)
  }

  trimws(value)
}

.strip_server_comment <- function(line) {
  chars <- strsplit(line, "", fixed = TRUE)[[1L]]
  in_single_quote <- FALSE
  i <- 1L
  while (i <= length(chars)) {
    char <- chars[[i]]
    if (char == "'") {
      if (in_single_quote && i < length(chars) && chars[[i + 1L]] == "'") {
        i <- i + 2L
        next
      }
      in_single_quote <- !in_single_quote
    } else if (char == "#" && !in_single_quote &&
               (i == 1L || grepl("[[:space:]]", chars[[i - 1L]]))) {
      return(paste0(chars[seq_len(i - 1L)], collapse = ""))
    }
    i <- i + 1L
  }
  line
}
