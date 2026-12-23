test_that("disease-favorable rule requires explicit multivariate clauses", {
  expect_error(climaterisk_hazard("generic disease weather","disease_favorable"), "clauses")
  h <- climaterisk_hazard("generic disease weather","disease_favorable",duration=2,
    parameters=list(clauses=list(
      list(variable="tmean",direction="between",lower=18,upper=28),
      list(variable="rh",direction="at_or_above",threshold=90),
      list(variable="leaf_wetness",direction="at_or_above",threshold=8)
    )), reference="test rule")
  expect_true(S7::S7_inherits(h,AcrHazard))
  expect_equal(h@type,"disease_favorable")
  expect_equal(length(h@parameters$clauses),3)
})

test_that("multivariate disease-favorable events match known truth", {
  d <- data.frame(date=as.Date("2026-03-01")+0:5,tmean=c(17,20,22,23,29,22),rh=c(95,92,94,95,95,80),leaf_wetness=c(10,9,10,11,12,10),tmin=10,tmax=30,precip=0)
  w <- climaterisk_weather(d,variables=c(tmin="tmin",tmax="tmax",tmean="tmean",precip="precip",rh="rh",leaf_wetness="leaf_wetness"),units=c(tmin="degC",tmax="degC",tmean="degC",precip="mm",rh="%",leaf_wetness="h/day"))
  h <- climaterisk_hazard("favorable","disease_favorable",duration=2,parameters=list(clauses=list(
    list(variable="tmean",direction="between",lower=18,upper=28),list(variable="rh",direction="at_or_above",threshold=90),list(variable="leaf_wetness",direction="at_or_above",threshold=8))),reference="test rule")
  e <- suppressWarnings(climaterisk_extremes(w,h))
  expect_equal(nrow(e$events),1)
  expect_equal(e$events$duration,3)
  expect_true(e$diagnostics$multivariate)
})

test_that("lodging proxy is explicitly labelled as a weather proxy", {
  h <- climaterisk_hazard("rain plus gust","lodging_proxy",parameters=list(clauses=list(
    list(variable="precip",direction="at_or_above",threshold=20),list(variable="wind_gust",direction="at_or_above",threshold=15))),reference="test proxy")
  expect_match(h@parameters$interpretation,"weather_proxy")
})
