test_that("public API exports are frozen; final version 1.2.0 is declared", {
  expected_classes <- c("AcrCrop", "AcrHazard", "AcrPlan", "AcrScenarioSpec")
  expected_functions <- c(
    "climaterisk_weather", "climaterisk_qc", "climaterisk_crop",
    "climaterisk_hazard", "climaterisk_plan", "climaterisk_indices",
    "climaterisk_stage", "climaterisk_balance", "climaterisk_extremes",
    "climaterisk_probability", "climaterisk_completion", "climaterisk_sowing",
    "climaterisk_compare", "climaterisk_compound", "climaterisk_uncertainty",
    "climaterisk_map", "climaterisk_zarc", "climaterisk_scenario",
    "climaterisk_forecast", "climaterisk_workflow", "climaterisk_report",
    "climaterisk_capabilities", "climaterisk_doctor", "climaterisk_table",
    # Fase 3 (1.2.0.9001) additions; Fase 1-2 API unchanged
    "climaterisk_bayes_risk", "climaterisk_bayes_brms",
    "climaterisk_extremes_trend", "climaterisk_pot",
    "climaterisk_dependence", "climaterisk_conformal",
    "climaterisk_partition", "climaterisk_storylines",
    "climaterisk_bias_adjust"
  )
  ex <- getNamespaceExports("agriClimateRisk")
  expect_setequal(ex, c(expected_classes, expected_functions))
  expect_equal(as.character(utils::packageVersion("agriClimateRisk")), "1.2.0")
})

test_that("frozen teaching datasets remain available", {
  files <- c(
    "acr_demo_tropical.csv", "acr_demo_semiarid.csv", "acr_demo_frost.csv",
    "acr_demo_chill.csv", "acr_demo_grid.csv", "acr_demo_cultivars.csv",
    "acr_demo_disease_lodging.csv", "acr_demo_spatial_risk.csv",
    "acr_demo_zarc.csv", "acr_demo_cmip.csv", "acr_demo_rwofost_output.csv",
    "acr_demo_apsim_output.csv", "acr_demo_dssat_output.csv",
    "acr_demo_pcse_output.csv", "acr_demo_aquacrop_output.csv",
    "acr_demo_hindcast.csv", "acr_demo_hindcast_obs.csv"
  )
  p <- system.file("extdata", files, package = "agriClimateRisk")
  expect_true(all(nzchar(p)))
  expect_true(all(file.exists(p)))
})

test_that("release citation resolves", {
  expect_silent(utils::citation("agriClimateRisk"))
})
