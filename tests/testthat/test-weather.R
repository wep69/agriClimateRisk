test_that("weather standardizes Kelvin and precipitation", {
  d <- data.frame(date=as.Date("2026-01-01")+0:1, tmin=c(283.15,284.15), tmax=c(303.15,304.15), p=c(0.001,0.002))
  w <- climaterisk_weather(d, variables=c(tmin="tmin",tmax="tmax",precip="p"), units=c(tmin="K",tmax="K",precip="m"))
  expect_equal(w$data$tmin, c(10,11), tolerance=1e-12)
  expect_equal(w$data$tmax, c(30,31), tolerance=1e-12)
  expect_equal(w$data$precip, c(1,2), tolerance=1e-12)
})

test_that("weather rejects negative precipitation", {
  d <- data.frame(date=as.Date("2026-01-01"), tmin=10, tmax=20, precip=-1)
  expect_error(climaterisk_weather(d, variables=c(tmin="tmin",tmax="tmax",precip="precip"), units=c(tmin="degC",tmax="degC",precip="mm")))
})

test_that("weather requires units", {
  d <- data.frame(date=as.Date("2026-01-01"), tmin=10, tmax=20)
  expect_error(climaterisk_weather(d, variables=c(tmin="tmin",tmax="tmax")))
})


test_that("noleap calendar rejects February 29", {
  d <- data.frame(date=as.Date("2024-02-29"), tmin=10, tmax=20)
  expect_error(climaterisk_weather(d, variables=c(tmin="tmin",tmax="tmax"), units=c(tmin="degC",tmax="degC"), calendar="noleap"))
})

test_that("360-day tabular calendar is not silently treated as Gregorian", {
  d <- data.frame(date=as.Date("2026-01-01"), tmin=10, tmax=20)
  expect_error(climaterisk_weather(d, variables=c(tmin="tmin",tmax="tmax"), units=c(tmin="degC",tmax="degC"), calendar="360_day"))
})


test_that("station vector with one identifier per row is accepted", {
  d <- data.frame(date=as.Date("2026-01-01")+0:1, tmin=c(10,11), tmax=c(20,21))
  w <- climaterisk_weather(d, station=c("A","B"), variables=c(tmin="tmin",tmax="tmax"), units=c(tmin="degC",tmax="degC"))
  expect_identical(w$data$.site_id, c("A","B"))
})


test_that("weather standardizes vapour pressure and RH extrema", {
  d <- data.frame(date=as.Date("2026-01-01"),tmin=20,tmax=30,rhmin=40,rhmax=90,ea_hpa=20,precip=0)
  w <- climaterisk_weather(d,variables=c(tmin="tmin",tmax="tmax",rhmin="rhmin",rhmax="rhmax",ea="ea_hpa",precip="precip"),units=c(tmin="degC",tmax="degC",rhmin="%",rhmax="%",ea="hPa",precip="mm"))
  expect_equal(w$data$ea,2)
  expect_equal(w$units[["ea"]],"kPa")
})
