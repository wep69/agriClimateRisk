test_that("concurrent compound events recover known overlap", {
  a <- fixture_event_object("heat",c("2020-01-10","2021-01-10","2022-01-10"),c("2020-01-12","2021-01-12","2022-01-12"),2020:2022)
  b <- fixture_event_object("dry",c("2020-01-11","2022-01-12","2024-01-10"),c("2020-01-14","2022-01-15","2024-01-12"),c(2020,2022,2024))
  out <- climaterisk_compound(list(a,b),relation="concurrent")
  expect_s3_class(out,"acr_compound")
  expect_equal(out$joint_summary$compound_events,2)
  expect_equal(out$joint_summary$probability,0.4)
})

test_that("sequential relation honors order and exact window", {
  a <- fixture_event_object("dry",c("2020-01-01","2021-01-01","2022-01-01"),c("2020-01-03","2021-01-03","2022-01-03"),2020:2022)
  b <- fixture_event_object("rain",c("2020-01-03","2021-01-08","2022-01-15"),c("2020-01-03","2021-01-08","2022-01-15"),2020:2022)
  out <- climaterisk_compound(list(a,b),relation="sequential",window=10,order=c("dry","rain"))
  expect_equal(out$joint_summary$compound_events,2)
  expect_true(all(out$matched_events$gap_days<=10))
})

test_that("copula path is not activated without separate validation", {
  a <- fixture_event_object("a","2020-01-01","2020-01-01",2020)
  b <- fixture_event_object("b","2020-01-01","2020-01-01",2020)
  expect_error(climaterisk_compound(list(a,b),method="copula"),"not enabled")
})
