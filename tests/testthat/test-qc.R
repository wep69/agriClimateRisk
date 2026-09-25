test_that("QC flags Tmin greater than Tmax", {
  w <- fixture_weather(); w$data$tmin[2] <- 50
  q <- climaterisk_qc(w)
  expect_true(any(q$flags$check == "consistency"))
})

test_that("QC repair is explicit and retains records", {
  w <- fixture_weather(); w$data$tmin[5] <- NA_real_
  q <- climaterisk_qc(w, action="repair", impute="linear", max_gap=1)
  expect_equal(nrow(q$repairs), 1)
  expect_false(is.na(q$repaired$data$tmin[5]))
  expect_true(is.na(q$data$tmin[5]))
})

test_that("QC never silently repairs", {
  w <- fixture_weather(); w$data$tmin[5] <- NA_real_
  q <- climaterisk_qc(w)
  expect_null(q$repaired)
})


test_that("QC catches RHmin greater than RHmax", {
  d <- data.frame(date=as.Date("2026-01-01"),tmin=20,tmax=30,rhmin=95,rhmax=60,precip=0)
  w <- climaterisk_weather(d,variables=c(tmin="tmin",tmax="tmax",rhmin="rhmin",rhmax="rhmax",precip="precip"),units=c(tmin="degC",tmax="degC",rhmin="%",rhmax="%",precip="mm"))
  q <- climaterisk_qc(w,checks="consistency")
  expect_true(any(q$flags$variable=="rhmin/rhmax"))
})
