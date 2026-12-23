test_that("identical baseline and future hazard regimes give zero scenario delta", {
  fx <- fixture_scenario_pair(warm=0, members=2)
  h <- climaterisk_hazard("warm threshold","heat",hazard_id="heat29",variable="tmax",threshold=29,duration=2,
    vulnerability=list(flowering=1), reference="test")
  out <- climaterisk_scenario(fx$reference, fx$future, fixture_scenario_crop(), list(h),
    baseline_period=c("2001-01-01","2003-12-31"), future_period=c("2041-01-01","2043-12-31"),
    scenario_metadata=list(scenario_id="zero_demo",members=fx$metadata), sowing_date="01-15")
  expect_s3_class(out,"acr_scenario")
  expect_true(all(abs(out$change$delta) < 1e-12))
  expect_true(S7::S7_inherits(out$spec, AcrScenarioSpec))
})

test_that("warming increases fixed-date flowering heat risk in known fixture", {
  fx <- fixture_scenario_pair(warm=8, members=2)
  out <- climaterisk_scenario(fx$reference, fx$future, fixture_scenario_crop(), list(fixture_scenario_heat()),
    baseline_period=c("2001-01-01","2003-12-31"), future_period=c("2041-01-01","2043-12-31"),
    scenario_metadata=list(scenario_id="warm_demo",members=fx$metadata), sowing_date="01-15")
  expect_true(any(out$change$delta > 0))
  expect_true(all(out$ensemble_agreement$direction %in% c("increase","mixed")))
})

test_that("future period cannot leak into bias-adjustment training", {
  fx <- fixture_scenario_pair(warm=2, members=2)
  expect_error(climaterisk_scenario(fx$reference, fx$future, fixture_scenario_crop(), list(fixture_scenario_heat()),
    baseline_period=c("2001-01-01","2003-12-31"), future_period=c("2041-01-01","2043-12-31"),
    bias_adjustment="qmap", training_period=c("2041-01-01","2041-12-31"),
    scenario_metadata=list(members=fx$metadata), sowing_date="01-15"), "training_period")
})

test_that("360_day is never converted silently", {
  fx <- fixture_scenario_pair(warm=2, members=1)
  fx$future[[1]]$time$calendar <- "360_day"
  expect_error(climaterisk_scenario(fx$reference, fx$future, fixture_scenario_crop(), list(fixture_scenario_heat()),
    baseline_period=c("2001-01-01","2003-12-31"), future_period=c("2041-01-01","2043-12-31"),
    scenario_metadata=list(members=fx$metadata), sowing_date="01-15"), "360_day")
})

test_that("sowing mode returns member window shifts", {
  fx <- fixture_scenario_pair(warm=8, members=2)
  out <- climaterisk_scenario(fx$reference, fx$future, fixture_scenario_crop(), list(fixture_scenario_heat()),
    baseline_period=c("2001-01-01","2003-12-31"), future_period=c("2041-01-01","2043-12-31"),
    scenario_metadata=list(scenario_id="window_demo",members=fx$metadata),
    sowing_dates=c("01-01","01-15","02-01"), completion_min=0.5)
  expect_identical(out$mode,"sowing")
  expect_true(nrow(out$window_change) > 0)
  expect_true(all(c("added_dates","lost_dates","jaccard") %in% names(out$window_change)))
})

test_that("scenario uncertainty decomposition partitions total SS by source", {
  fx <- fixture_scenario_pair(warm=5, members=4)
  out <- climaterisk_scenario(fx$reference, fx$future, fixture_scenario_crop(), list(fixture_scenario_heat()),
    baseline_period=c("2001-01-01","2003-12-31"), future_period=c("2041-01-01","2043-12-31"),
    scenario_metadata=list(scenario_id="decomp_demo",members=fx$metadata), sowing_date="01-15")
  u <- climaterisk_uncertainty(out, sources="gcm", method="decompose")
  expect_s3_class(u,"acr_uncertainty")
  expect_equal(u$summary$between_variance + u$summary$within_variance, u$summary$total_variance, tolerance=1e-12)
})

test_that("qmap backend is optional and records diagnostics", {
  skip_if_not_installed("qmap")
  fx <- fixture_scenario_pair(warm=2, members=1)
  out <- climaterisk_scenario(fx$reference, fx$future, fixture_scenario_crop(), list(fixture_scenario_heat()),
    baseline_period=c("2001-01-01","2003-12-31"), future_period=c("2041-01-01","2043-12-31"),
    bias_adjustment="qmap", training_period=c("2001-01-01","2003-12-31"),
    scenario_metadata=list(members=fx$metadata,qstep=0.1), sowing_date="01-15")
  expect_true(all(out$bias_diagnostics$backend == "qmap"))
})

test_that("xsdba QDM backend is optional and explicitly identified", {
  skip_if_not_installed("reticulate")
  if (!reticulate::py_module_available("xsdba")) skip("Python module xsdba is unavailable")
  if (!reticulate::py_module_available("xarray")) skip("Python module xarray is unavailable")
  if (!reticulate::py_module_available("pandas")) skip("Python module pandas is unavailable")
  fx <- fixture_scenario_pair(warm=2, members=1)
  out <- climaterisk_scenario(fx$reference, fx$future, fixture_scenario_crop(), list(fixture_scenario_heat()),
    baseline_period=c("2001-01-01","2003-12-31"), future_period=c("2041-01-01","2043-12-31"),
    bias_adjustment="xsdba", training_period=c("2001-01-01","2003-12-31"),
    scenario_metadata=list(members=fx$metadata,xsdba_method="QuantileDeltaMapping",nquantiles=10), sowing_date="01-15")
  expect_true(all(out$bias_diagnostics$backend == "xsdba"))
  expect_true(all(out$bias_diagnostics$method == "QuantileDeltaMapping"))
})


test_that("scenario aggregation preserves metrics with NA hazard or stage keys", {
  fx <- fixture_scenario_pair(warm=4, members=2)
  out <- climaterisk_scenario(fx$reference, fx$future, fixture_scenario_crop(), list(fixture_scenario_heat()),
    baseline_period=c("2001-01-01","2003-12-31"), future_period=c("2041-01-01","2043-12-31"),
    scenario_metadata=list(scenario_id="na_key_demo",members=fx$metadata),
    sowing_dates=c("01-01","01-15","02-01"), completion_min=0.5)
  expect_true(any(out$ensemble_agreement$metric == "completion_probability"))
  expect_true(any(is.na(out$ensemble_agreement$hazard_id[out$ensemble_agreement$metric == "completion_probability"])))
  u <- suppressWarnings(climaterisk_uncertainty(out, sources="gcm", method="decompose"))
  expect_true(any(u$summary$metric == "completion_probability"))
})
