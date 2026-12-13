test_that("as_renderer validates the renderer", {
  expect_error(as_renderer(1), "not a function")
  expect_error(as_renderer(function(file) file), "two arguments")
  expect_error(as_renderer(function(file, data, extra) file), "two arguments")

  renderer <- as_renderer(function(file, data) file)
  expect_s3_class(renderer, "renderer")
  expect_type(renderer, "closure")
})

test_that("engine sets the renderer", {
  on.exit(.globals$renderer <- NULL)

  app <- Ambiorix$new()
  expect_no_warning(app$engine(function(file, data) "rendered"))
  expect_s3_class(.globals$renderer, "renderer")

  resp <- Response$new()$render("render.html", list(title = "hello"))
  expect_equal(resp$body, "rendered")

  expect_no_warning(app$engine(use_html_template()))
  expect_equal(class(.globals$renderer), c("renderer", "function"))

  expect_error(app$engine(function(file) file), "two arguments")
})

test_that("use is deprecated for renderers", {
  on.exit(.globals$renderer <- NULL)

  app <- Ambiorix$new()
  renderer <- as_renderer(function(file, data) "rendered")
  expect_warning(app$use(renderer), "Use `engine` instead of `use`")
  expect_identical(.globals$renderer, renderer)
})

test_that("a router does not take a renderer", {
  on.exit(.globals$renderer <- NULL)

  router <- Router$new("/users")
  expect_output(
    router$engine(function(file, data) "rendered"),
    "Cannot pass renderer to `Router`"
  )
  expect_null(.globals$renderer)
})
