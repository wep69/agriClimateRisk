test_that("GDD matches hand calculation", {
  d <- data.frame(date=as.Date("2026-01-01")+0:2, tmin=c(10,12,14), tmax=c(30,28,26), rain=0)
  w <- climaterisk_weather(d, variables=c(tmin="tmin",tmax="tmax",precip="rain"), units=c(tmin="degC",tmax="degC",precip="mm"))
  out <- climaterisk_indices(w, "gdd", method=list(gdd=list(tbase=10)))
  expect_equal(out$values$value, c(10,10,10), tolerance=1e-12)
})

test_that("GDD upper cap is applied", {
  d <- data.frame(date=as.Date("2026-01-01"), tmin=20, tmax=50, precip=0)
  w <- climaterisk_weather(d, variables=c(tmin="tmin",tmax="tmax",precip="precip"), units=c(tmin="degC",tmax="degC",precip="mm"))
  out <- climaterisk_indices(w, "gdd", method=list(gdd=list(tbase=10,tupper=30)))
  expect_equal(out$values$value, 15)
})

test_that("annual precipitation sum is recovered", {
  w <- fixture_weather(); out <- climaterisk_indices(w, "precip_total", by="year", na_policy="omit")
  expect_equal(out$values$value, sum(w$data$precip))
})


test_that("indices refuse duplicated site-date records", {
  w <- fixture_weather(); w$data <- rbind(w$data, w$data[1,])
  expect_error(climaterisk_indices(w, "gdd"))
})
