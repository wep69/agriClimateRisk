test_that("AcrScenarioSpec validates period and member metadata contracts", {
  x <- AcrScenarioSpec(scenario_id="demo",baseline_period=c("1991-01-01","1995-12-31"),future_period=c("2041-01-01","2045-12-31"),
    gcm=c("A","B"),member=c("r1","r1"),ssp=c("SSP2-4.5","SSP2-4.5"),calendar="gregorian",bias_adjustment="none",training_period=character(),spatial_resolution=NULL,provenance=list())
  expect_no_error(S7::validate(x))
  expect_error(AcrScenarioSpec(scenario_id="demo",baseline_period="1991-01-01",future_period=c("2041-01-01","2045-12-31"),
    gcm="A",member="r1",ssp="SSP2-4.5",calendar="gregorian",bias_adjustment="none",training_period=character(),spatial_resolution=NULL,provenance=list()))
})
