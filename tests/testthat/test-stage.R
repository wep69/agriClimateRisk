test_that("thermal stage boundaries are recovered from known truth", {
  d <- data.frame(date=as.Date("2026-01-01")+0:49, tmin=10, tmax=30, precip=0)
  w <- climaterisk_weather(d, variables=c(tmin="tmin",tmax="tmax",precip="precip"), units=c(tmin="degC",tmax="degC",precip="mm"))
  crop <- climaterisk_crop("toy", stages=data.frame(stage_id=c("s1","s2"), thermal_end=c(50,100)), thermal=list(tbase=10,tupper=40))
  ph <- climaterisk_stage(w, crop, as.Date("2026-01-01"))
  expect_equal(ph$stages$stage_end, as.Date(c("2026-01-05","2026-01-10")))
  expect_true(ph$completion$complete)
})

test_that("MM-DD sowing dates expand across weather years", {
  p <- system.file("extdata","acr_demo_tropical.csv",package="agriClimateRisk")
  d <- read.csv(p)
  w <- climaterisk_weather(d, station="station", variables=c(tmin="tmin",tmax="tmax",precip="precip"), units=c(tmin="degC",tmax="degC",precip="mm"))
  ph <- climaterisk_stage(w, fixture_crop(), "02-01")
  expect_gte(nrow(ph$completion), 2)
})


test_that("thermal phenology refuses a missing calendar day", {
  w <- fixture_weather(); w$data <- w$data[-5,]
  expect_error(climaterisk_stage(w, fixture_crop(), as.Date("2026-01-01")))
})


test_that("thermal stage date intervals do not overlap", {
  d <- data.frame(date=as.Date("2026-01-01")+0:19,tmin=10,tmax=30,precip=0)
  w <- climaterisk_weather(d,variables=c(tmin="tmin",tmax="tmax",precip="precip"),units=c(tmin="degC",tmax="degC",precip="mm"))
  crop <- climaterisk_crop("toy",stages=data.frame(stage_id=c("s1","s2"),thermal_end=c(50,100)),thermal=list(tbase=10,tupper=40))
  ph <- climaterisk_stage(w,crop,as.Date("2026-01-01"))
  expect_equal(ph$stages$stage_start,as.Date(c("2026-01-01","2026-01-06")))
  expect_true(ph$stages$stage_end[1] < ph$stages$stage_start[2])
})
