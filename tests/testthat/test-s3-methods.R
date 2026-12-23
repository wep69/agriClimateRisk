test_that("core results expose data-frame coercion", {
  idx <- climaterisk_indices(fixture_weather(), "gdd")
  expect_true(is.data.frame(as.data.frame(idx)))
})

test_that("0.2 result objects expose intended S3 methods", {
  w <- fixture_weather()
  crop <- fixture_crop(); crop@water <- list(kc=1,p=.5,root_depth_m=1)
  bal <- climaterisk_balance(w,crop,list(theta_fc=.30,theta_wp=.15),et0="provided",et0_values=rep(4,10))
  ev <- suppressWarnings(climaterisk_extremes(w,climaterisk_hazard("heat","heat",threshold=35,duration=2),exposure_window="observed"))
  risk <- suppressWarnings(climaterisk_probability(ev,method="empirical",min_n=1))
  expect_s3_class(bal,"acr_balance")
  expect_s3_class(ev,"acr_event")
  expect_s3_class(risk,"acr_risk")
  expect_true(is.data.frame(as.data.frame(bal)))
  expect_true(is.data.frame(as.data.frame(ev)))
  expect_true(is.data.frame(as.data.frame(risk)))
  expect_true(is.data.frame(summary(bal)))
  expect_true(is.data.frame(summary(ev)))
  expect_true(is.data.frame(summary(risk)))
})

test_that("0.3 decision results expose intended S3 methods", {
  w <- fixture_decision_weather(2020:2022, heat_window=TRUE)
  crop <- fixture_early_crop()
  heat <- climaterisk_hazard("flowering heat","heat",threshold=35,duration=2,
    vulnerability=list(flowering=1),hazard_id="heat_flowering")
  completion <- climaterisk_completion(w,crop,c("01-01","02-01"),deadline=60)
  sowing <- climaterisk_sowing(w,crop,list(heat),c("01-01","02-01"),deadline=60)
  comparison <- climaterisk_compare(completion,completion,metric="completion",labels=c("a","b"))
  for (obj in list(completion,sowing,comparison)) {
    expect_true(is.data.frame(as.data.frame(obj)))
    expect_true(is.data.frame(summary(obj)))
  }
})


test_that("0.4 result objects expose intended S3 methods", {
  a <- fixture_event_object("a","2020-01-01","2020-01-01",2020)
  b <- fixture_event_object("b","2020-01-01","2020-01-01",2020)
  compound <- climaterisk_compound(list(a,b))
  uncertainty <- suppressWarnings(climaterisk_uncertainty(compound,method="bootstrap",R=200,seed=1))
  for (obj in list(compound,uncertainty)) {
    expect_true(is.data.frame(as.data.frame(obj)))
    expect_true(is.data.frame(summary(obj)))
  }
})


test_that("0.5 result objects expose intended S3 methods", {
  zarc <- climaterisk_zarc(source="bundled",crop="MILHO_DEMO",uf="PB")
  expect_true(is.data.frame(as.data.frame(zarc)))
  expect_true(is.data.frame(summary(zarc)))

  if (requireNamespace("sf",quietly=TRUE)) {
    d <- utils::read.csv(system.file("extdata","acr_demo_spatial_risk.csv",package="agriClimateRisk"))
    map <- climaterisk_map(d,"heat_risk",backend="sf",method="native_grid")
    expect_true(is.data.frame(as.data.frame(map)))
    expect_true(is.data.frame(summary(map)))
  }
})

test_that("acr_scenario S3 methods expose scenario summaries", {
  fx <- fixture_scenario_pair(warm=8, members=2)
  out <- climaterisk_scenario(fx$reference, fx$future, fixture_scenario_crop(), list(fixture_scenario_heat()),
    baseline_period=c("2001-01-01","2003-12-31"), future_period=c("2041-01-01","2043-12-31"),
    scenario_metadata=list(scenario_id="s3_demo",members=fx$metadata), sowing_date="01-15")
  expect_s3_class(out,"acr_scenario")
  expect_true(is.data.frame(summary(out)))
  expect_true(is.data.frame(as.data.frame(out)))
  expect_output(print(out),"acr_scenario")
})


test_that("0.8 forecast result exposes intended S3 methods", {
  fc <- utils::read.csv(system.file("extdata","acr_demo_hindcast.csv",package="agriClimateRisk"))
  ob <- utils::read.csv(system.file("extdata","acr_demo_hindcast_obs.csv",package="agriClimateRisk"))
  obj <- climaterisk_forecast(
    fc[fc$hazard_id=="heat35",], ob[ob$hazard_id=="heat35",],
    group_by=c("hazard_id","stage_id","sowing_key","lead")
  )
  expect_true(is.data.frame(summary(obj)))
  expect_true(is.data.frame(as.data.frame(obj)))
  expect_output(print(obj),"acr_forecast")
})

test_that("0.9 workflow and report results expose intended S3 methods", {
  w <- fixture_decision_weather(2020:2021)
  plan <- climaterisk_plan(w)
  flow <- climaterisk_workflow(
    plan, stages=FALSE, indices=TRUE, extremes=FALSE, probability=FALSE
  )
  rep <- climaterisk_report(flow,format="md",render=FALSE)
  for (obj in list(flow,rep)) {
    expect_true(is.data.frame(summary(obj)))
    expect_true(is.data.frame(as.data.frame(obj)))
  }
  expect_output(print(flow),"acr_workflow")
  expect_output(print(rep),"acr_report")
})
