test_that("parse_json works correctly", {
  # empty body
  req <- mockRequest()
  req$rook.input <- list(read = function() raw(), rewind = function() NULL)
  result <- parse_json(req)
  expect_null(result)

  # JSON object
  json_data <- '{"name": "John", "age": 30, "active": true}'
  req <- mockRequest()
  req$rook.input <- list(
    read = function() charToRaw(json_data),
    rewind = function() NULL
  )
  result <- parse_json(req)
  expected <- list(name = "John", age = 30L, active = TRUE)
  expect_equal(result, expected)

  req <- mockRequest()
  req$rook.input <- list(
    read = function() charToRaw('{"invalid": json}'),
    rewind = function() NULL
  )
  expect_error(parse_json(req))

  # JSON array of objects keeps its wire structure, no data frame collapse
  json_array <- '[{"id": 1}, {"id": 2}]'
  req <- mockRequest()
  req$rook.input <- list(
    read = function() charToRaw(json_array),
    rewind = function() NULL
  )
  result <- parse_json(req)
  expected <- list(list(id = 1L), list(id = 2L))
  expect_equal(result, expected)

  # collapsing is available per call
  result <- parse_json(req, arr_of_objs_to_df = TRUE)
  expect_equal(result, data.frame(id = 1:2))

  # an array of one is marked, so it is not a scalar
  req <- mockRequest()
  req$rook.input <- list(
    read = function() charToRaw('{"tags":["a"],"title":"a"}'),
    rewind = function() NULL
  )
  result <- parse_json(req)
  expect_identical(result, list(tags = I("a"), title = "a"))

  # an integer past R's range is a whole double, not a string; one that
  # fits is still an integer
  req <- mockRequest()
  req$rook.input <- list(
    read = function() {
      charToRaw('{"id":3000000000,"n":10,"ids":[3000000000,10]}')
    },
    rewind = function() NULL
  )
  result <- parse_json(req)
  expect_identical(result$id, 3e9)
  expect_identical(result$n, 10L)
  expect_identical(result$ids, c(3e9, 10))

  # the old reading is a call away
  result <- parse_json(req, int64 = "string")
  expect_identical(result$id, "3000000000")

  # empty JSON object
  req <- mockRequest()
  req$rook.input <- list(
    read = function() charToRaw("{}"),
    rewind = function() NULL
  )
  result <- parse_json(req)
  expected <- list()
  names(expected) <- character()
  expect_equal(result, expected)

  # empty JSON array
  req <- mockRequest()
  req$rook.input <- list(
    read = function() charToRaw("[]"),
    rewind = function() NULL
  )
  result <- parse_json(req)
  expected <- list()
  expect_equal(result, expected)

  # custom parser override
  custom_parser <- function(body, ...) {
    list(custom = "parsed", raw_length = length(body))
  }
  old <- options(AMBIORIX_JSON_PARSER = custom_parser)
  on.exit(options(old), add = TRUE)

  req <- mockRequest()
  req$rook.input <- list(
    read = function() charToRaw('{"test": "data"}'),
    rewind = function() NULL
  )
  result <- parse_json(req)
  expect_equal(result$custom, "parsed")
  expect_equal(result$raw_length, nchar('{"test": "data"}'))
})

test_that("parse_form_urlencoded works correctly", {
  # empty body
  req <- mockRequest()
  req$rook.input <- list(read = function() raw(), rewind = function() NULL)
  result <- parse_form_urlencoded(req)
  expect_null(result)

  # simple form data
  form_data <- "name=John&age=30&active=true"
  req <- mockRequest()
  req$rook.input <- list(
    read = function() charToRaw(form_data),
    rewind = function() NULL
  )
  result <- parse_form_urlencoded(req)
  expect_equal(result$name, "John")
  expect_equal(result$age, "30")
  expect_equal(result$active, "true")

  # values containing `=` split on the first `=` only (e.g. base64 tokens)
  req <- mockRequest()
  req$rook.input <- list(
    read = function() charToRaw("invalid=form=data=here&token=abc=="),
    rewind = function() NULL
  )
  result <- parse_form_urlencoded(req)
  expect_equal(
    result,
    list(invalid = "form=data=here", token = "abc==")
  )

  # URL-encoded special characters and `+` as space
  form_data <- "message=Hello+World%21&plus=a%2Bb&email=user%40example.com"
  req <- mockRequest()
  req$rook.input <- list(
    read = function() charToRaw(form_data),
    rewind = function() NULL
  )
  result <- parse_form_urlencoded(req)
  expect_equal(result$message, "Hello World!")
  expect_equal(result$plus, "a+b")
  expect_equal(result$email, "user@example.com")

  # empty values and bare keys
  form_data <- "empty=&filled=value&another=&flag"
  req <- mockRequest()
  req$rook.input <- list(
    read = function() charToRaw(form_data),
    rewind = function() NULL
  )
  result <- parse_form_urlencoded(req)
  expect_equal(result$empty, "")
  expect_equal(result$filled, "value")
  expect_equal(result$another, "")
  expect_equal(result$flag, "")

  # duplicate keys are preserved in order
  req <- mockRequest()
  req$rook.input <- list(
    read = function() charToRaw("tag=a&n=1&tag=b"),
    rewind = function() NULL
  )
  result <- parse_form_urlencoded(req)
  expect_identical(result, list(tag = "a", n = "1", tag = "b"))

  # leading `?` is literal in form bodies (not a query string)
  req <- mockRequest()
  req$rook.input <- list(
    read = function() charToRaw("?a=1"),
    rewind = function() NULL
  )
  expect_identical(parse_form_urlencoded(req), list("?a" = "1"))

  # embedded NUL byte is rejected
  req <- mockRequest()
  req$rook.input <- list(
    read = function() charToRaw("a=foo%00bar"),
    rewind = function() NULL
  )
  expect_error(parse_form_urlencoded(req), "NUL")

  # custom parser override
  custom_parser <- function(body, ...) {
    list(custom = "form_parsed", body_length = length(body))
  }
  old <- options(AMBIORIX_FORM_URLENCODED_PARSER = custom_parser)
  on.exit(options(old), add = TRUE)

  req <- mockRequest()
  req$rook.input <- list(
    read = function() charToRaw("test=data"),
    rewind = function() NULL
  )
  result <- parse_form_urlencoded(req)
  expect_equal(result$custom, "form_parsed")
  expect_equal(result$body_length, nchar("test=data"))
})

test_that("parse_multipart works correctly", {
  # empty body
  req <- mockRequest()
  req$rook.input <- list(read = function() raw(), rewind = function() NULL)
  req$CONTENT_TYPE <- "multipart/form-data; boundary=----WebKitFormBoundary"
  result <- parse_multipart(req)
  expect_null(result)

  # simple multipart data with text fields
  boundary <- "----WebKitFormBoundary7MA4YWxkTrZu0gW"
  multipart_body <- paste0(
    "--",
    boundary,
    "\r\n",
    "Content-Disposition: form-data; name=\"username\"\r\n\r\n",
    "john_doe\r\n",
    "--",
    boundary,
    "\r\n",
    "Content-Disposition: form-data; name=\"email\"\r\n\r\n",
    "john@example.com\r\n",
    "--",
    boundary,
    "--\r\n"
  )

  req <- mockRequest()
  req$rook.input <- list(
    read = function() charToRaw(multipart_body),
    rewind = function() NULL
  )
  req$CONTENT_TYPE <- paste0("multipart/form-data; boundary=", boundary)
  result <- parse_multipart(req)

  expect_equal(result$username, "john_doe")
  expect_equal(result$email, "john@example.com")

  # multipart with file upload
  file_content <- "file content here"
  multipart_with_file <- paste0(
    "--",
    boundary,
    "\r\n",
    "Content-Disposition: form-data; name=\"document\"; filename=\"test.txt\"\r\n",
    "Content-Type: text/plain\r\n\r\n",
    file_content,
    "\r\n",
    "--",
    boundary,
    "\r\n",
    "Content-Disposition: form-data; name=\"description\"\r\n\r\n",
    "A test file\r\n",
    "--",
    boundary,
    "--\r\n"
  )

  req <- mockRequest()
  req$rook.input <- list(
    read = function() charToRaw(multipart_with_file),
    rewind = function() NULL
  )
  req$CONTENT_TYPE <- paste0("multipart/form-data; boundary=", boundary)
  result <- parse_multipart(req)

  # file should retain its structure
  expect_true("filename" %in% names(result$document))
  expect_equal(result$document$filename, "test.txt")
  expect_equal(result$document$content_type, "text/plain")
  expect_equal(rawToChar(result$document$value), file_content)

  # text field should be converted to character
  expect_equal(result$description, "A test file")

  # custom parser override
  custom_parser <- function(body, content_type, ...) {
    list(custom = "multipart_parsed", content_type = content_type)
  }
  old <- options(AMBIORIX_MULTIPART_FORM_DATA_PARSER = custom_parser)
  on.exit(options(old), add = TRUE)

  req <- mockRequest()
  req$rook.input <- list(
    read = function() charToRaw("dummy"),
    rewind = function() NULL
  )
  req$CONTENT_TYPE <- "multipart/form-data; boundary=test"
  result <- parse_multipart(req)
  expect_equal(result$custom, "multipart_parsed")
  expect_equal(result$content_type, "multipart/form-data; boundary=test")
})

test_that("parse_query_string handles edge cases", {
  # empty inputs
  expect_identical(parse_query_string(""), list())
  expect_identical(parse_query_string("?"), list())
  expect_identical(parse_query_string(NULL), list())
  expect_identical(parse_query_string(character()), list())
  expect_identical(parse_query_string(NA_character_), list())
  expect_identical(parse_query_string("&&&"), list())

  # strips a single leading `?` by default
  expect_identical(parse_query_string("?a=1&b=2"), list(a = "1", b = "2"))
  expect_identical(parse_query_string("??a=1"), list("?a" = "1"))

  # empty segments and bare keys
  expect_identical(
    parse_query_string("&a=1&&b=&flag&"),
    list(a = "1", b = "", flag = "")
  )

  # `+`, `%2B`, invalid/incomplete `%` sequences, `%%20`
  expect_identical(
    parse_query_string("a=hello+world&b=1%2B2&c=%%20&d=%ZZ&e=100%25&f=%2"),
    list(
      a = "hello world",
      b = "1+2",
      c = "% ",
      d = "%ZZ",
      e = "100%",
      f = "%2"
    )
  )

  # valid UTF-8 and invalid UTF-8 bytes
  res <- parse_query_string("ok=caf%C3%A9&bad=%ff%fe&latin1=caf%E9")
  expect_identical(res$ok, "caf\u00e9")
  expect_true(validUTF8(res$ok))
  expect_false(validUTF8(res$bad))
  expect_false(validUTF8(res$latin1))

  # embedded NUL rejected (percent-encoded and raw)
  expect_error(parse_query_string("a=x%00y"), "NUL")
  expect_error(
    parse_query_string(as.raw(c(0x61L, 0x3dL, 0x00L))),
    "NUL"
  )

  # non-scalar character vector is rejected
  expect_error(parse_query_string(c("a=1", "b=2")), "scalar")

  # large percent-encoded values (> 4 KB stack buffer, exercises R_alloc + vmax)
  big_a <- paste0(rep("hello%20world", 500), collapse = "")
  big_b <- paste0(rep("foo+bar", 800), collapse = "")
  big_res <- parse_query_string(paste0("a=", big_a, "&b=", big_b))
  expect_identical(big_res$a, paste0(rep("hello world", 500), collapse = ""))
  expect_identical(big_res$b, paste0(rep("foo bar", 800), collapse = ""))

  # Request$new parses QUERY_STRING via parse_query_string
  raw_req <- new.env(parent = emptyenv())
  raw_req$QUERY_STRING <- "?tag=r&msg=hello+world&tag=web"
  raw_req$HEADERS <- list()
  req <- Request$new(raw_req)
  expect_identical(
    req$query,
    list(tag = "r", msg = "hello world", tag = "web")
  )
})

test_that("parse_multipart handles binary files, headers, and malformed input", {
  boundary <- "----AmbiorixTestBoundary"
  content_type <- paste0("multipart/form-data; boundary=", boundary)

  # binary file with NUL bytes, arbitrary bytes, and boundary text mid-line
  bin_bytes <- as.raw(c(
    0x89L,
    0x50L,
    0x4eL,
    0x47L,
    0x00L,
    0x0dL,
    0x0aL,
    0xffL,
    0xfeL
  ))
  midline_text <- charToRaw(paste0("prefix --", boundary, " suffix"))
  payload_bytes <- c(bin_bytes, midline_text)

  body_raw <- c(
    charToRaw("ignored preamble\r\n--"),
    charToRaw(boundary),
    charToRaw(
      "\r\nContent-Disposition: form-data; name=\"file\"; filename=\"a; \\\"b\\\".bin\"\r\n"
    ),
    charToRaw("content-type: application/octet-stream\r\n\r\n"),
    payload_bytes,
    charToRaw("\r\n--"),
    charToRaw(boundary),
    charToRaw("\r\nContent-Disposition: form-data; name=\"empty\"\r\n\r\n"),
    charToRaw("\r\n--"),
    charToRaw(boundary),
    charToRaw("\r\nContent-Disposition: form-data; name=\"notes\"\r\n\r\n"),
    charToRaw("line1\r\nline2\r\n"),
    charToRaw("\r\n--"),
    charToRaw(boundary),
    charToRaw("--\r\nignored epilogue")
  )

  req <- mockRequest()
  req$rook.input <- list(read = function() body_raw, rewind = function() NULL)
  req$CONTENT_TYPE <- paste0(
    "multipart/form-data; BOUNDARY=\"",
    boundary,
    "\""
  )

  result <- parse_multipart(req)
  expect_identical(result$file$value, payload_bytes)
  expect_identical(result$file$filename, 'a; "b".bin')
  expect_identical(result$file$content_type, "application/octet-stream")
  expect_identical(result$file$content_disposition, "form-data")
  expect_identical(result$file$name, "file")
  expect_identical(result$empty, "")
  expect_identical(result$notes, "line1\r\nline2\r\n")

  # RFC 5987 filename* and empty file upload
  rfc_body <- paste0(
    "--",
    boundary,
    "\r\n",
    "Content-Disposition: form-data; name=\"doc\"; filename=\"cafe.txt\"; ",
    "filename*=UTF-8''caf%C3%A9.txt\r\n",
    "Content-Type: text/plain\r\n\r\n",
    "\r\n",
    "--",
    boundary,
    "--\r\n"
  )
  req <- mockRequest()
  req$rook.input <- list(
    read = function() charToRaw(rfc_body),
    rewind = function() NULL
  )
  req$CONTENT_TYPE <- content_type
  result <- parse_multipart(req)
  expect_identical(result$doc$filename, "caf\u00e9.txt")
  expect_identical(result$doc$value, raw())

  # LF-only multipart body and duplicate text field names
  lf_body <- paste0(
    "--",
    boundary,
    "\n",
    "Content-Disposition: form-data; name=\"choice\"\n\n",
    "one\n",
    "--",
    boundary,
    "\n",
    "Content-Disposition: form-data; name=\"choice\"\n\n",
    "two\n",
    "--",
    boundary,
    "--\n"
  )
  req <- mockRequest()
  req$rook.input <- list(
    read = function() charToRaw(lf_body),
    rewind = function() NULL
  )
  req$CONTENT_TYPE <- content_type
  expect_identical(parse_multipart(req), list(choice = "one", choice = "two"))

  # empty multipart body (closing boundary only)
  req <- mockRequest()
  req$rook.input <- list(
    read = function() charToRaw(paste0("--", boundary, "--\r\n")),
    rewind = function() NULL
  )
  req$CONTENT_TYPE <- content_type
  expect_identical(parse_multipart(req), list())

  # malformed cases error cleanly
  # missing boundary in Content-Type
  req <- mockRequest()
  req$rook.input <- list(
    read = function() charToRaw("abc"),
    rewind = function() NULL
  )
  req$CONTENT_TYPE <- "multipart/form-data"
  expect_error(parse_multipart(req), "boundary")

  # missing closing boundary
  req <- mockRequest()
  req$rook.input <- list(
    read = function() {
      charToRaw(paste0(
        "--",
        boundary,
        "\r\nContent-Disposition: form-data; name=\"a\"\r\n\r\nval\r\n"
      ))
    },
    rewind = function() NULL
  )
  req$CONTENT_TYPE <- content_type
  expect_error(parse_multipart(req), "closing boundary")

  # oversized boundary is rejected
  long_boundary <- strrep("a", 255)
  req <- mockRequest()
  req$rook.input <- list(
    read = function() {
      charToRaw(paste0("--", long_boundary, "--\r\n"))
    },
    rewind = function() NULL
  )
  req$CONTENT_TYPE <- paste0("multipart/form-data; boundary=", long_boundary)
  expect_error(parse_multipart(req), "maximum length")

  # boundary at maximum length (254 bytes) is accepted
  max_boundary <- strrep("b", 254)
  req <- mockRequest()
  req$rook.input <- list(
    read = function() {
      charToRaw(paste0("--", max_boundary, "--\r\n"))
    },
    rewind = function() NULL
  )
  req$CONTENT_TYPE <- paste0("multipart/form-data; boundary=", max_boundary)
  expect_identical(parse_multipart(req), list())

  # embedded NUL byte in text field
  req <- mockRequest()
  req$rook.input <- list(
    read = function() {
      c(
        charToRaw(paste0(
          "--",
          boundary,
          "\r\nContent-Disposition: form-data; name=\"a\"\r\n\r\n"
        )),
        as.raw(c(0x61L, 0x00L, 0x62L)),
        charToRaw(paste0("\r\n--", boundary, "--\r\n"))
      )
    },
    rewind = function() NULL
  )
  req$CONTENT_TYPE <- content_type
  expect_error(parse_multipart(req), "NUL")
})
