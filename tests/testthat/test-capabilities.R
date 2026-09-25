test_that("capability registry has unique feature-engine pairs", {
  x <- climaterisk_capabilities()
  key <- paste(x$capabilities$feature, x$capabilities$engine)
  expect_false(anyDuplicated(key) > 0)
  expect_true(any(x$capabilities$feature == "gdd" & x$capabilities$status == "implemented"))
})
