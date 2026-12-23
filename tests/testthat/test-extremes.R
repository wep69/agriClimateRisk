test_that("heat runs are detected with known truth", {
  w <- fixture_weather()
  h <- climaterisk_hazard("heat", "heat", threshold=35, duration=2)
  e <- suppressWarnings(climaterisk_extremes(w,h)) # partial-year guardrail: asserted in test-fase1-regression.R
  expect_s3_class(e,"acr_event")
  expect_equal(nrow(e$events),1)
  expect_equal(e$events$duration,4)
})

test_that("dry spell detects consecutive low-rain days", {
  w <- fixture_weather()
  h <- climaterisk_hazard("dry", "dry_spell", threshold=1, duration=2)
  e <- suppressWarnings(climaterisk_extremes(w,h))
  expect_true(nrow(e$events) >= 1)
  expect_true(all(e$events$duration >= 2))
})

test_that("water stress uses balance output not precipitation proxy", {
  w <- fixture_weather(); crop <- fixture_crop(); crop@water <- list(kc=1.2,p=.4,root_depth_m=.5)
  b <- climaterisk_balance(w,crop,list(theta_fc=.25,theta_wp=.15),et0="provided",et0_values=rep(8,10))
  h <- climaterisk_hazard("root stress","water_deficit",threshold=.95,duration=1)
  e <- suppressWarnings(climaterisk_extremes(b,h))
  expect_s3_class(e,"acr_event")
  expect_equal(e$hazard@variable,"ks")
})


test_that("stage-aligned exposure crossing New Year stays in sowing replicate", {
  d <- data.frame(date=seq(as.Date("2025-12-01"),as.Date("2026-02-15"),by="day"),tmin=-1,tmax=9,precip=0)
  w <- climaterisk_weather(d,variables=c(tmin="tmin",tmax="tmax",precip="precip"),units=c(tmin="degC",tmax="degC",precip="mm"))
  crop <- climaterisk_crop("winter crop",stages=data.frame(stage_id="winter",thermal_end=120),thermal=list(tbase=0,tupper=30))
  st <- climaterisk_stage(w,crop,as.Date("2025-12-15"))
  h <- climaterisk_hazard("frost","frost",threshold=0,duration=1)
  e <- climaterisk_extremes(w,h,crop=crop,stages=st)
  expect_equal(length(unique(e$exposure$year)),1)
  expect_equal(unique(e$exposure$year),2025)
})


test_that("calendar gaps cannot create artificial multi-day runs", {
  d <- data.frame(date=as.Date("2026-01-01")+c(0,2),tmin=20,tmax=c(37,38),precip=0)
  w <- climaterisk_weather(d,variables=c(tmin="tmin",tmax="tmax",precip="precip"),units=c(tmin="degC",tmax="degC",precip="mm"))
  e <- suppressWarnings(climaterisk_extremes(w,climaterisk_hazard("heat","heat",threshold=35,duration=2),na_policy="break_run"))
  expect_equal(nrow(e$events),0)
  expect_false(e$exposure$complete_dates)
})
