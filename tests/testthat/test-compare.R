test_that("completion comparison uses the first object as descriptive reference", {
  w <- fixture_decision_weather(2020:2022, heat_window=FALSE)
  early <- climaterisk_completion(w,fixture_early_crop(),c("01-01","03-01"),deadline=60)
  late <- climaterisk_completion(w,fixture_late_crop(),c("01-01","03-01"),deadline=60)
  out <- climaterisk_compare(early,late,metric="completion",labels=c("early","late"))
  expect_s3_class(out,"acr_comparison")
  expect_true(all(out$contrasts$difference == -1))
  expect_identical(out$uncertainty$contrast_interval,"not_computed_without_paired_design")
})

test_that("risk comparison audits hazard definitions", {
  w <- fixture_decision_weather(2020:2022, heat_window=TRUE)
  crop <- fixture_early_crop()
  h1 <- climaterisk_hazard("heat","heat",threshold=35,duration=2,hazard_id="shared_heat")
  h2 <- climaterisk_hazard("heat","heat",threshold=37,duration=2,hazard_id="shared_heat")
  a <- climaterisk_sowing(w,crop,list(h1),c("01-01","02-01"),deadline=60)
  b <- climaterisk_sowing(w,crop,list(h2),c("01-01","02-01"),deadline=60)
  expect_error(climaterisk_compare(a,b,metric="risk",labels=c("a","b")),"incompatible definitions")
})

test_that("sowing-window comparison can return cultivar Pareto ranking", {
  w <- fixture_decision_weather(2020:2022, heat_window=TRUE)
  h <- climaterisk_hazard("heat","heat",threshold=35,duration=2,hazard_id="heat")
  a <- climaterisk_sowing(w,fixture_early_crop(),list(h),c("01-01","02-01","03-01"),deadline=60)
  b <- climaterisk_sowing(w,fixture_late_crop(),list(h),c("01-01","02-01","03-01"),deadline=100)
  out <- climaterisk_compare(a,b,metric="window",rank="pareto",labels=c("early","late"))
  expect_true(is.data.frame(out$ranked))
  expect_true("pareto" %in% names(out$ranked))
})

test_that("window comparison rejects different candidate grids", {
  w <- fixture_decision_weather(2020:2022, heat_window=TRUE)
  h <- climaterisk_hazard("heat","heat",threshold=35,duration=2,hazard_id="heat")
  a <- climaterisk_sowing(w,fixture_early_crop(),list(h),c("01-01","02-01","03-01"),deadline=60)
  b <- climaterisk_sowing(w,fixture_late_crop(),list(h),c("01-01","02-01"),deadline=100)
  expect_error(climaterisk_compare(a,b,metric="window",labels=c("early","late")),"not comparable")
})

test_that("window comparison rejects different hard constraints", {
  w <- fixture_decision_weather(2020:2022, heat_window=TRUE)
  h <- climaterisk_hazard("heat","heat",threshold=35,duration=2,hazard_id="heat")
  a <- climaterisk_sowing(w,fixture_early_crop(),list(h),c("01-01","02-01","03-01"),deadline=60)
  b <- climaterisk_sowing(w,fixture_late_crop(),list(h),c("01-01","02-01","03-01"),deadline=100,
    constraints=data.frame(metric="risk_heat",operator="<=",value=0.5))
  expect_error(climaterisk_compare(a,b,metric="window",labels=c("early","late")),"not comparable")
})
