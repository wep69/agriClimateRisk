test_that("Pareto analysis recovers the known heat-avoidance dates", {
  w <- fixture_decision_weather(2020:2022, heat_window=TRUE)
  crop <- fixture_early_crop()
  heat <- climaterisk_hazard("flowering heat","heat",threshold=35,duration=2,
    vulnerability=list(flowering=1),hazard_id="heat_flowering")
  out <- climaterisk_sowing(w,crop,list(heat),c("01-01","02-01","03-01"),deadline=60)
  expect_s3_class(out,"acr_sowing")
  feb <- out$candidates[out$candidates$sowing_key=="02-01",]
  expect_equal(feb$risk_heat_flowering,1)
  expect_false(feb$pareto)
  expect_true(all(out$candidates$pareto[out$candidates$sowing_key %in% c("01-01","03-01")]))
})

test_that("hard constraints are applied before Pareto status", {
  w <- fixture_decision_weather(2020:2022, heat_window=TRUE)
  crop <- fixture_early_crop()
  heat <- climaterisk_hazard("flowering heat","heat",threshold=35,duration=2,
    vulnerability=list(flowering=1),hazard_id="heat_flowering")
  out <- climaterisk_sowing(w,crop,list(heat),c("01-01","02-01","03-01"),deadline=60,
    constraints=data.frame(metric="risk_heat_flowering",operator="<=",value=0))
  expect_false(out$candidates$is_feasible[out$candidates$sowing_key=="02-01"])
  expect_false(out$candidates$pareto[out$candidates$sowing_key=="02-01"])
})

test_that("weighted utility is absent unless weights are explicit", {
  w <- fixture_decision_weather(2020:2022, heat_window=TRUE)
  crop <- fixture_early_crop()
  heat <- climaterisk_hazard("flowering heat","heat",threshold=35,duration=2,
    vulnerability=list(flowering=1),hazard_id="heat_flowering")
  a <- climaterisk_sowing(w,crop,list(heat),c("01-01","02-01","03-01"),deadline=60)
  expect_true(all(is.na(a$candidates$utility)))
  b <- climaterisk_sowing(w,crop,list(heat),c("01-01","02-01","03-01"),deadline=60,
    weights=c(completion_probability=.6,risk_heat_flowering=.4))
  expect_true(any(is.finite(b$candidates$utility)))
})

test_that("water hazards require a balance or explicit soil input", {
  w <- fixture_decision_weather(2020:2022, heat_window=FALSE)
  crop <- fixture_early_crop()
  dry <- climaterisk_hazard("water stress","water_deficit",threshold=.8,duration=2,hazard_id="water_stress")
  expect_error(climaterisk_sowing(w,crop,list(dry),c("01-01","02-01"),deadline=60),"require either")
})
