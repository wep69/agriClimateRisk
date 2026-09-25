test_that("completion recovers known thermal cycles", {
  w <- fixture_decision_weather(2020:2022, heat_window=FALSE)
  crop <- fixture_early_crop()
  out <- climaterisk_completion(w,crop,c("01-01","03-01"),deadline=60)
  expect_s3_class(out,"acr_completion")
  expect_true(all(out$summary$probability == 1))
  expect_true(all(out$summary$n == 3))
  expect_true(all(out$replicates$days_to_maturity >= 0, na.rm=TRUE))
})

test_that("maturity after deadline is a biological timing failure", {
  w <- fixture_decision_weather(2020:2022, heat_window=FALSE)
  crop <- fixture_late_crop()
  out <- climaterisk_completion(w,crop,"01-01",deadline=60)
  expect_true(all(out$summary$probability == 0))
  expect_true(any(out$replicates$failure_reason == "maturity_after_deadline"))
})

test_that("weather ending before unresolved deadline is censored", {
  w <- fixture_decision_weather(2020:2022, heat_window=FALSE)
  crop <- fixture_late_crop()
  out <- climaterisk_completion(w,crop,"12-15",deadline=100)
  last <- out$replicates[out$replicates$year==2022,,drop=FALSE]
  expect_false(last$valid_exposure)
  expect_equal(last$failure_reason,"censored_weather_end")
  expect_equal(out$summary$n,2)
})

test_that("observed fatal hazard is a terminal failure even before deadline", {
  w <- fixture_decision_weather(2020:2022, heat_window=TRUE)
  crop <- fixture_early_crop()
  heat <- climaterisk_hazard("fatal flowering heat","heat",threshold=35,duration=2,
    vulnerability=list(flowering=1),hazard_id="fatal_heat")
  out <- climaterisk_completion(w,crop,"02-01",deadline=60,fatal_hazards=list(heat))
  expect_true(any(out$replicates$fatal_event))
  expect_true(all(out$summary$probability == 0))
})


test_that("multiple terminal hazards are retained rather than overwritten", {
  w <- fixture_decision_weather(2020:2022, heat_window=TRUE)
  crop <- fixture_early_crop()
  h1 <- climaterisk_hazard("fatal flowering heat","heat",threshold=35,duration=2,
    vulnerability=list(flowering=1),hazard_id="fatal_heat_a")
  h2 <- climaterisk_hazard("second flowering heat","heat",threshold=36,duration=2,
    vulnerability=list(flowering=1),hazard_id="fatal_heat_b")
  out <- climaterisk_completion(w,crop,"02-01",deadline=60,fatal_hazards=list(h1,h2))
  ids <- out$replicates$fatal_hazard_id[out$replicates$fatal_event]
  expect_true(all(grepl("fatal_heat_a", ids)))
  expect_true(all(grepl("fatal_heat_b", ids)))
})