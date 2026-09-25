test_that("hazard defaults and contracts are explicit", {
  h <- climaterisk_hazard("flowering heat", "heat")
  expect_true(S7::S7_inherits(h, AcrHazard))
  expect_equal(h@variable, "tmax")
  expect_equal(h@threshold, 35)
  expect_equal(h@duration, 2L)
})

test_that("hazard rejects invalid duration", {
  expect_error(climaterisk_hazard("bad", "heat", duration=0))
})
