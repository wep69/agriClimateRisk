test_that("workflow executes requested steps in dependency order", {
  w <- fixture_decision_weather(2020:2022)
  crop <- fixture_early_crop()
  heat <- climaterisk_hazard(
    "flowering heat", "heat", hazard_id = "heat35", threshold = 35,
    duration = 1L, vulnerability = list(flowering = 1)
  )
  plan <- climaterisk_plan(w, crop, list(heat), sowing_dates = c("01-01", "01-05"))
  out <- suppressWarnings(climaterisk_workflow(plan, completion = TRUE)) # small_n guardrail asserted in regression tests
  expect_s3_class(out, "acr_workflow")
  expect_true(all(c("stage", "indices", "extremes:heat35", "probability:heat35", "completion") %in% out$graph$step))
  expect_true(all(c("weather", "stage", "indices", "extremes", "probability", "completion") %in% names(out$results)))
})

test_that("workflow disabling prevents hidden computation", {
  w <- fixture_decision_weather(2020:2021)
  plan <- climaterisk_plan(w)
  out <- climaterisk_workflow(
    plan, stages = FALSE, indices = TRUE, extremes = FALSE,
    probability = FALSE, completion = FALSE
  )
  expect_identical(names(out$results), c("weather", "indices"))
  expect_false(any(grepl("extremes|probability|stage", out$graph$step)))
})

test_that("workflow cache key invalidates changed settings", {
  w <- fixture_decision_weather(2020:2021)
  plan <- climaterisk_plan(w)
  d <- tempfile("acr-cache-")
  dir.create(d)
  a <- climaterisk_workflow(
    plan, stages = FALSE, indices = TRUE, extremes = FALSE,
    probability = FALSE, cache = TRUE, cache_dir = d
  )
  b <- climaterisk_workflow(
    plan, stages = FALSE, indices = TRUE, extremes = FALSE,
    probability = FALSE, cache = TRUE, cache_dir = d
  )
  c <- climaterisk_workflow(
    plan, stages = FALSE, indices = TRUE, extremes = FALSE,
    probability = FALSE, cache = TRUE, cache_dir = d,
    indices_args = list(indices = "precip_total")
  )
  expect_false(a$cache$hit)
  expect_true(b$cache$hit)
  expect_false(c$cache$hit)
  expect_false(identical(a$cache$key, c$cache$key))
})

test_that("workflow seed is deterministic and recorded", {
  w <- fixture_decision_weather(2020:2021)
  plan <- climaterisk_plan(w, seed = 19L)
  a <- climaterisk_workflow(plan, stages = FALSE, indices = TRUE, extremes = FALSE, probability = FALSE)
  b <- climaterisk_workflow(plan, stages = FALSE, indices = TRUE, extremes = FALSE, probability = FALSE)
  expect_identical(a$provenance$seed, 19L)
  expect_identical(a$results$indices$values, b$results$indices$values)
})

test_that("workflow exposes performance and intermediate objects", {
  w <- fixture_decision_weather(2020:2021)
  plan <- climaterisk_plan(w)
  out <- climaterisk_workflow(plan, stages = FALSE, indices = TRUE, extremes = FALSE, probability = FALSE)
  expect_true(all(c("elapsed_seconds", "object_bytes") %in% names(out$timings)))
  expect_true(out$performance$total_elapsed_seconds >= 0)
  expect_s3_class(out$results$indices, "acr_index")
})

test_that("water-balance hazards require explicit soil parameters", {
  w <- fixture_decision_weather(2020:2021)
  crop <- fixture_early_crop()
  h <- climaterisk_hazard(
    "water stress", "water_deficit", hazard_id = "wd",
    variable = "ks", threshold = 0.8, direction = "below", duration = 1L
  )
  plan <- climaterisk_plan(w, crop, list(h), sowing_dates = c("01-01", "01-05"))
  expect_error(climaterisk_workflow(plan), "balance_args\\$soil")
})
