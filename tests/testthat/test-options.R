test_that("options", {
  old <- options(ambiorix.port.force = 3000L)
  on.exit(options(old), add = TRUE)
  app <- Ambiorix$new()
  expect_equal(app$port, 3000L)
})
