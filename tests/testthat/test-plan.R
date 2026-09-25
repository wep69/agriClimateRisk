test_that("AcrPlan captures a stable recipe", {
  p <- climaterisk_plan(fixture_weather(), fixture_crop(), sowing_dates="01-02", seed=42)
  expect_true(S7::S7_inherits(p, AcrPlan))
  expect_true(nzchar(p@metadata$plan_hash))
})

test_that("future hazard execution is rejected in 0.1.0", {
  expect_error(climaterisk_plan(fixture_weather(), hazards=list(list(type="heat"))))
})


test_that("plan rejects invalid seed without coercion", {
  expect_error(climaterisk_plan(fixture_weather(), seed=-1))
})

test_that("0.2 plan accepts validated single hazards", {
  w <- fixture_weather(); c <- fixture_crop(); h <- climaterisk_hazard("heat","heat",threshold=35,duration=2)
  p <- climaterisk_plan(w,crop=c,hazards=list(h),seed=11)
  expect_equal(length(p@hazards),1)
  expect_true(S7::S7_inherits(p@hazards[[1]],AcrHazard))
})


test_that("0.9 plan hash includes complete hazard semantics", {
  w <- fixture_weather()
  c <- fixture_crop()
  h1 <- climaterisk_hazard("heat","heat",hazard_id="heat",threshold=35,duration=2,
    vulnerability=list(flowering=1))
  h2 <- climaterisk_hazard("heat","heat",hazard_id="heat",threshold=36,duration=2,
    vulnerability=list(flowering=1))
  h3 <- climaterisk_hazard("heat","heat",hazard_id="heat",threshold=35,duration=2,
    vulnerability=list(flowering=0.5))
  p1 <- climaterisk_plan(w,crop=c,hazards=list(h1))
  p2 <- climaterisk_plan(w,crop=c,hazards=list(h2))
  p3 <- climaterisk_plan(w,crop=c,hazards=list(h3))
  expect_false(identical(p1@metadata$plan_hash,p2@metadata$plan_hash))
  expect_false(identical(p1@metadata$plan_hash,p3@metadata$plan_hash))
})
