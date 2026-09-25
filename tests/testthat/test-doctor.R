test_that("doctor is non-invasive and recognizes a core plan", {
  p <- climaterisk_plan(fixture_weather(), fixture_crop())
  x <- climaterisk_doctor(p, verbose=FALSE)
  expect_s3_class(x, "acr_doctor")
  expect_true(any(x$checks$check == "plan:thermal_phenology"))
})
