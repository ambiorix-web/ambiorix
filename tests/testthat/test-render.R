test_that("as_renderer validates the renderer", {
  expect_error(as_renderer(1), "not a function")
  expect_error(as_renderer(function(file) file), "two arguments")
  expect_error(as_renderer(function(file, data, extra) file), "two arguments")

  renderer <- as_renderer(function(file, data) file)
  expect_s3_class(renderer, "renderer")
  expect_type(renderer, "closure")
})
