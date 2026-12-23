test_that("bootstrap uncertainty is reproducible", {
  w <- fixture_decision_weather(2020:2022,heat_window=TRUE)
  h <- climaterisk_hazard("heat","heat",threshold=35,duration=2,hazard_id="heat")
  e <- climaterisk_extremes(w,h)
  r <- climaterisk_probability(e,group_by=c("hazard_id",".site_id"),min_n=1)
  u1 <- suppressWarnings(climaterisk_uncertainty(r,method="bootstrap",R=200,seed=123))
  u2 <- suppressWarnings(climaterisk_uncertainty(r,method="bootstrap",R=200,seed=123))
  expect_s3_class(u1,"acr_uncertainty")
  expect_equal(u1$draws,u2$draws)
})

test_that("Monte Carlo propagation requires explicit recomputation and bounds", {
  obj <- climaterisk_completion(fixture_decision_weather(2020:2022,FALSE),fixture_early_crop(),c("01-01","02-01"),deadline=60)
  rec <- function(parameters, object) c(threshold_response=parameters[["threshold"]]^2)
  u <- climaterisk_uncertainty(obj,method="monte_carlo",R=200,seed=7,
    distributions=list(threshold=list(dist="uniform",min=1,max=2,lower=0,upper=3)),recompute=rec)
  expect_equal(nrow(u$draws),200)
  expect_true(all(u$draws$value>=1 & u$draws$value<=4))
  expect_error(climaterisk_uncertainty(obj,method="monte_carlo",R=200,seed=7,
    distributions=list(threshold=list(dist="normal",mean=0,sd=10,lower=-1,upper=1)),recompute=rec),"outside declared")
})

test_that("ensemble uncertainty retains common comparable strata", {
  w <- fixture_decision_weather(2020:2022,FALSE); crop <- fixture_early_crop()
  a <- climaterisk_completion(w,crop,c("01-01","02-01"),deadline=60)
  b <- climaterisk_completion(w,crop,c("01-01","02-01"),deadline=60)
  u <- suppressWarnings(climaterisk_uncertainty(list(m1=a,m2=b),method="ensemble",sources="members"))
  expect_s3_class(u,"acr_uncertainty")
  expect_true(all(u$summary$mean>=0 & u$summary$mean<=1))
})

test_that("parallel and premature decomposition remain explicit", {
  w <- fixture_decision_weather(2020:2022,FALSE); crop <- fixture_early_crop()
  a <- climaterisk_completion(w,crop,c("01-01","02-01"),deadline=60)
  expect_error(climaterisk_uncertainty(a,parallel=TRUE),"disabled")
  expect_error(climaterisk_uncertainty(a,method="decompose"),"requires an acr_scenario")
})
