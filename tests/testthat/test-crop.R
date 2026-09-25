test_that("AcrCrop standardizes stage starts", {
  c <- fixture_crop()
  expect_equal(c@stages$thermal_start, c(0,50,150,250))
  expect_true(S7::S7_inherits(c, AcrCrop))
})

test_that("AcrCrop rejects invalid thermal intervals", {
  expect_error(climaterisk_crop("maize", stages=data.frame(stage_id=c("a","b"), thermal_start=c(0,90), thermal_end=c(100,80))))
})

test_that("crop id is deterministic", {
  c <- climaterisk_crop("Common bean", "Early 1", stages=data.frame(stage_id="cycle", thermal_end=300))
  expect_identical(c@crop_id, "common_bean_early_1")
})


test_that("AcrCrop rejects gaps between declared thermal stages", {
  expect_error(climaterisk_crop("toy", stages=data.frame(stage_id=c("a","b"), thermal_start=c(0,120), thermal_end=c(100,200))))
})
