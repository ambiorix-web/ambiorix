test_that("response", {
  # errors
  expect_error(response())

  # basic response
  res <- response(charToRaw("1"))
  expect_snapshot(res)
  expect_equal(res$status, 200L)
  expect_equal(res$body, charToRaw("1"))
  expect_equal(res$headers, list())

  # 404
  res <- response_404(I("404"))
  expect_equal(res$status, 404L)
  expect_equal(res$body, I("404"))
  expect_equal(
    res$headers,
    list(
      `Content-Type` = content_html()
    )
  )

  # 500
  res <- response_500("error")
  expect_equal(res$status, 500L)
  expect_equal(res$body, "error")
  expect_equal(
    res$headers,
    list(
      `Content-Type` = content_html()
    )
  )
  expect_true(is_response(res))
})

test_that("Response", {
  res <- Response$new()
  expect_s3_class(res, "Response")
  expect_snapshot(res)

  # htmltools
  resp <- res$send(
    htmltools::p("hello")
  )
  expect_equal(resp$body, htmltools::HTML("<p>hello</p>"))

  # factor
  resp <- res$send(as.factor("hello"))
  expect_equal(resp$body, "hello")

  # status
  res$set_status(404L)
  expect_equal(res$status, 404L)

  res$status <- 200L
  expect_equal(res$status, 200L)

  # sendf
  resp <- res$sendf("hello %s", "world")
  expect_equal(resp$body, "hello world")

  # text
  resp <- res$text("hello")
  expect_equal(resp$body, "hello")
  expect_equal(
    resp$headers[["Content-Type"]],
    content_plain()
  )

  # file
  expect_error(res$send_file("missing.html"), "Cannot find missing.html")
  resp <- res$send_file("file.html")
  expect_true(is.raw(resp$body))
  expect_equal(
    resp$body,
    readBin(
      con = "file.html",
      what = "raw",
      n = file.size("file.html")
    )
  )

  # redirect
  resp <- res$redirect("/")
  expect_equal(resp$headers$Location, "/")

  redirect_res <- Response$new()
  resp <- redirect_res$redirect("/default-redirect")
  expect_equal(resp$status, 302L)
  expect_equal(resp$headers$Location, "/default-redirect")

  redirect_res$status <- 308L
  resp <- redirect_res$redirect("/permanent-redirect")
  expect_equal(resp$status, 308L)

  redirect_res$status <- 404L
  resp <- redirect_res$redirect("/fallback-redirect")
  expect_equal(resp$status, 302L)

  # render
  expect_error(res$render("missing.html"), "Cannot find missing.html")
  resp <- res$render("render.html", list(title = "hello"))
  expect_equal(
    resp$body,
    "<html>\n<script>console.log('tests');</script>\n  <body>\n    <h1>hello</h1>\n  </body>\n</html>"
  )
  resp <- res$render("render.R", list(title = "hello"))
  expect_equal(
    resp$body,
    "<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n<meta charset=\"utf-8\"/>\n<style>body{background-color:none;}</style>\n\n\n</head>\n<html>\n  <title>hello</title>\n  <body>\n    <p>hello</p>\n  </body>\n</html>\n</html>"
  )
  resp <- res$render("render.R", list(title = robj(list(x = 1))))
  expect_equal(
    resp$body,
    "<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n<meta charset=\"utf-8\"/>\n<style>body{background-color:none;}</style>\n\n\n</head>\n<html>\n  <title>1</title>\n  <body>\n    <p>hello</p>\n  </body>\n</html>\n</html>"
  )
  expect_error(robj())
  expect_error(jobj())
  expect_snapshot(print(robj(list(x = 1L))))
  expect_snapshot(print(jobj(list(x = 1L))))

  # json
  resp <- res$json(list(1, 2))
  expect_equal(
    resp$body,
    serialise(list(1, 2))
  )
  expect_equal(
    resp$headers[["Content-Type"]],
    content_json()
  )

  # csv
  resp <- res$csv(cars[1, ])
  expect_equal(
    resp$body,
    "speed,dist\n4,2\n"
  )
  expect_equal(
    resp$headers[["Content-Type"]],
    content_csv()
  )

  # tsv
  resp <- res$tsv(cars[1, ])
  expect_equal(
    resp$body,
    "speed\tdist\n4\t2\n"
  )
  expect_equal(
    resp$headers[["Content-Type"]],
    content_tsv()
  )

  # md
  resp <- res$md("render.md", list(title = "hello"))
  expect_equal(
    resp$body,
    "<script>console.log('tests');</script>\n<h1>hello</h1>\n"
  )

  # png
  img <- "logo.png"
  resp <- res$png(img)
  response <- paste0(
    as.character(head(resp$body)),
    collapse = ""
  )
  expect_equal(
    response,
    "89504e470d0a"
  )

  # image
  resp <- res$image(img)
  response <- paste0(
    as.character(head(resp$body)),
    collapse = ""
  )
  expect_equal(
    response,
    "89504e470d0a"
  )
  expect_error(res$image())
  expect_error(res$image("file.wrongExtension"))

  # ggplot2
  plot <- ggplot2::ggplot(cars)
  resp <- res$ggplot2(plot)
  response <- paste0(
    as.character(head(resp$body)),
    collapse = ""
  )
  expect_equal(
    response,
    "89504e470d0a"
  )

  # header
  expect_error(res$header())
  expect_error(res$header("xxx"))
  res$header("xxx", "hello")
  expect_equal(
    res$get_header("xxx"),
    "hello"
  )

  # content type json
  res$header_content_json()
  expect_equal(
    res$get_header("Content-Type"),
    content_json()
  )

  # content type html
  res$header_content_html()
  expect_equal(
    res$get_header("Content-Type"),
    content_html()
  )

  # content type plain
  res$header_content_plain()
  expect_equal(
    res$get_header("Content-Type"),
    content_plain()
  )

  # content type csv
  res$header_content_csv()
  expect_equal(
    res$get_header("Content-Type"),
    content_csv()
  )

  # content type tvs
  res$header_content_tsv()
  expect_equal(
    res$get_header("Content-Type"),
    content_tsv()
  )

  # get headers
  headers <- res$get_headers()
  expect_type(headers, "list")
  # Content-Length is the size of the PNG ggsave() wrote, which depends on
  # the device
  expect_gt(headers[["Content-Length"]], 0)
  expect_equal(
    headers[names(headers) != "Content-Length"],
    list(
      "Content-Type" = content_tsv(),
      "Location" = "/",
      "Content-Disposition" = "attachment;charset=UTF-8;filename=data.tsv",
      "xxx" = "hello"
    )
  )

  expect_error(res$headers("error"))
  expect_type(res$headers, "list")

  # set headers
  expect_error(res$set_headers())
  expect_error(res$set_headers("error"))
  res$set_headers(list(x = 1))
  headers <- res$get_headers()
  expect_equal(
    headers$x,
    1L
  )

  expect_error(res$headers <- "error")
})
