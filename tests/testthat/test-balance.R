test_that("provided ET0 balance closes exactly", {
  w <- fixture_weather()
  crop <- fixture_crop()
  crop@water <- list(kc=1, p=0.5, root_depth_m=1)
  b <- climaterisk_balance(w,crop,soil=list(theta_fc=0.30,theta_wp=0.15),et0="provided",et0_values=rep(4,10))
  expect_s3_class(b,"acr_balance")
  expect_lt(max(abs(b$closure$residual)),1e-10)
  expect_true(all(b$daily$depletion >= 0 & b$daily$depletion <= b$daily$taw))
})

test_that("Hargreaves route requires latitude", {
  w <- fixture_weather()
  crop <- fixture_crop(); crop@water <- list(kc=1,p=.5,root_depth_m=1)
  expect_error(climaterisk_balance(w,crop,list(theta_fc=.3,theta_wp=.15),et0="hargreaves"),"latitude")
})


test_that("each site starts with its own depletion state", {
  d <- data.frame(date=rep(as.Date("2026-01-01")+0:2,2), station=rep(c("A","B"),each=3), tmin=20,tmax=30,precip=c(0,0,0,50,0,0))
  w <- climaterisk_weather(d,station="station",variables=c(tmin="tmin",tmax="tmax",precip="precip"),units=c(tmin="degC",tmax="degC",precip="mm"))
  crop <- fixture_crop(); crop@water <- list(kc=1,p=.5,root_depth_m=1)
  b <- climaterisk_balance(w,crop,list(theta_fc=.30,theta_wp=.15),et0="provided",et0_values=rep(4,6),initial_depletion=20)
  first <- b$daily[!duplicated(b$daily$.site_id),]
  expect_equal(first$depletion, c(24,0), tolerance=1e-10)
  expect_lt(max(abs(b$closure$residual)),1e-10)
})
