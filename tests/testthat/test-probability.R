test_that("probability denominator uses valid exposure", {
  w <- fixture_weather()
  h <- climaterisk_hazard("heat", "heat", threshold=35, duration=2)
  e <- suppressWarnings(climaterisk_extremes(w,h,exposure_window="observed"))
  r <- climaterisk_probability(e,group_by=c("hazard_id",".site_id"),method="wilson",min_n=1)
  expect_s3_class(r,"acr_risk")
  expect_equal(r$probability$n,1)
  expect_equal(r$probability$events,1)
  expect_equal(r$probability$probability,1)
})

test_that("Wilson interval handles zero events", {
  w <- fixture_weather()
  h <- climaterisk_hazard("impossible heat","heat",threshold=100,duration=1)
  e <- suppressWarnings(climaterisk_extremes(w,h,exposure_window="observed"))
  r <- climaterisk_probability(e,group_by=c("hazard_id",".site_id"),method="wilson",min_n=1)
  expect_equal(r$probability$events,0)
  expect_true(r$probability$lower >= 0 & r$probability$upper <= 1)
})


test_that("default probability grouping works without stage alignment", {
  w <- fixture_weather(); h <- climaterisk_hazard("heat","heat",threshold=35,duration=2)
  e <- suppressWarnings(climaterisk_extremes(w,h,exposure_window="observed"))
  r <- suppressWarnings(climaterisk_probability(e,method="empirical",min_n=1))
  expect_equal(nrow(r$probability),1)
  expect_equal(r$probability$probability,1)
})


test_that("date gaps invalidate propagated exposure", {
  d <- data.frame(date=as.Date("2026-01-01")+c(0,1,3,4),station="A",tmin=20,tmax=c(36,37,38,39),precip=0)
  w <- climaterisk_weather(d,station="station",variables=c(tmin="tmin",tmax="tmax",precip="precip"),units=c(tmin="degC",tmax="degC",precip="mm"))
  h <- climaterisk_hazard("heat","heat",threshold=35,duration=2)
  e <- suppressWarnings(climaterisk_extremes(w,h,na_policy="propagate"))
  expect_false(e$exposure$valid_exposure)
  expect_error(suppressWarnings(climaterisk_probability(e,method="empirical")),"No valid complete exposures")
})
