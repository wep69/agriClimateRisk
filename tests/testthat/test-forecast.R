member_table <- function(prob, observed, m = 10L) {
  stopifnot(length(prob) == length(observed))
  fc <- list(); k <- 0L
  for (i in seq_along(prob)) {
    n_event <- as.integer(round(prob[i] * m))
    for (j in seq_len(m)) {
      k <- k + 1L
      fc[[k]] <- data.frame(case_id = paste0("c", i), member = paste0("m", j), occurred = as.integer(j <= n_event))
    }
  }
  list(forecast = do.call(rbind, fc), observed = data.frame(case_id = paste0("c", seq_along(observed)), observed = observed))
}

test_that("perfect event forecasts have zero Brier score and perfect discrimination", {
  x <- member_table(c(0, 1, 0, 1), c(0, 1, 0, 1), m = 10)
  out <- climaterisk_forecast(x$forecast, x$observed, reference = "climatology", min_cases = 2)
  expect_s3_class(out, "acr_forecast")
  expect_equal(out$scores$brier_score, 0, tolerance = 1e-12)
  expect_equal(out$scores$brier_skill_score, 1, tolerance = 1e-12)
  expect_equal(out$scores$roc_auc, 1, tolerance = 1e-12)
})

test_that("fair Brier correction matches finite-ensemble formula", {
  x <- member_table(c(0.4, 0.6), c(0, 1), m = 5)
  out <- climaterisk_forecast(x$forecast, x$observed, reference = "climatology", min_cases = 2)
  p <- out$probabilities$probability
  o <- out$probabilities$observed
  expected <- (p-o)^2 - p*(1-p)/(5-1)
  expect_equal(out$probabilities$fair_brier_case, expected, tolerance = 1e-12)
  expect_equal(out$scores$fair_brier_score, mean(expected), tolerance = 1e-12)
})

test_that("leave-one-out climatology excludes the verifying case", {
  x <- member_table(c(0.2, 0.5, 0.8), c(0, 1, 1), m = 10)
  out <- climaterisk_forecast(x$forecast, x$observed, min_cases = 2)
  expect_equal(out$probabilities$reference_probability, c(1, 0.5, 0.5), tolerance = 1e-12)
})

test_that("reliability bins conserve all cases and Wilson intervals bound frequency", {
  x <- member_table(c(0.1,0.2,0.4,0.6,0.8,0.9), c(0,0,0,1,1,1), m = 10)
  out <- climaterisk_forecast(x$forecast, x$observed, reliability_bins = 3, min_cases = 2)
  expect_equal(sum(out$reliability$n), 6)
  expect_true(all(out$reliability$lower <= out$reliability$observed_frequency))
  expect_true(all(out$reliability$upper >= out$reliability$observed_frequency))
})

test_that("ROC AUC is one under perfect ranking", {
  x <- member_table(c(0.1,0.2,0.8,0.9), c(0,0,1,1), m = 10)
  out <- climaterisk_forecast(x$forecast, x$observed, min_cases = 2)
  expect_equal(out$scores$roc_auc, 1, tolerance = 1e-12)
})

test_that("economic value is calculated only when cost and loss are explicit", {
  x <- member_table(c(0,1,0,1), c(0,1,0,1), m = 10)
  no_value <- climaterisk_forecast(x$forecast, x$observed, decision_thresholds = 0.5, min_cases = 2)
  expect_true(all(is.na(no_value$decisions$relative_economic_value)))
  value <- climaterisk_forecast(x$forecast, x$observed, decision_thresholds = 0.5,
    cost_loss = list(cost = 0.2, loss = 1), min_cases = 2)
  expect_equal(value$decisions$relative_economic_value, 1, tolerance = 1e-12)
})

test_that("forecast cases require matched observations", {
  x <- member_table(c(0.2,0.8), c(0,1), m = 10)
  expect_error(climaterisk_forecast(x$forecast, x$observed[1,,drop=FALSE], min_cases = 2), "missing")
})

test_that("duplicate ensemble members within a case are rejected", {
  x <- member_table(c(0.2,0.8), c(0,1), m = 10)
  bad <- rbind(x$forecast, x$forecast[1,,drop=FALSE])
  expect_error(climaterisk_forecast(bad, x$observed, min_cases = 2), "at most once")
})

test_that("AUC is NA when the verifying sample has only one class", {
  x <- member_table(c(0.1,0.2,0.3), c(0,0,0), m = 10)
  out <- climaterisk_forecast(x$forecast, x$observed, min_cases = 2)
  expect_true(is.na(out$scores$roc_auc))
  expect_true(is.finite(out$scores$brier_score))
})

test_that("bundled hindcast fixture has positive discrimination by construction", {
  fc <- utils::read.csv(system.file("extdata","acr_demo_hindcast.csv",package="agriClimateRisk"))
  ob <- utils::read.csv(system.file("extdata","acr_demo_hindcast_obs.csv",package="agriClimateRisk"))
  out <- climaterisk_forecast(fc, ob, group_by=c("hazard_id","stage_id","sowing_key","lead"))
  expect_true(all(out$scores$roc_auc > 0.5))
  expect_true(all(out$scores$fair_brier_skill_score > 0))
})

test_that("bundled hindcast scores match independently frozen golden values", {
  fc <- utils::read.csv(system.file("extdata","acr_demo_hindcast.csv",package="agriClimateRisk"))
  ob <- utils::read.csv(system.file("extdata","acr_demo_hindcast_obs.csv",package="agriClimateRisk"))
  # Golden values live with the tests since Fase 4: inst/validation
  # is process residue and no longer ships in the tarball.
  expected <- utils::read.csv(testthat::test_path("forecast_expected_0.8.0.csv"))
  out <- climaterisk_forecast(fc, ob, group_by=c("hazard_id","stage_id","sowing_key","lead"))
  got <- merge(out$scores, expected[c("hazard_id","stage_id","sowing_key","lead")],
    by=c("hazard_id","stage_id","sowing_key","lead"), sort=TRUE)
  exp <- expected[order(expected$hazard_id,expected$stage_id,expected$sowing_key,expected$lead),]
  got <- got[order(got$hazard_id,got$stage_id,got$sowing_key,got$lead),]
  for (nm in c("brier_score","fair_brier_score","reference_brier_score",
               "brier_skill_score","fair_brier_skill_score","roc_auc")) {
    expect_equal(got[[nm]], exp[[nm]], tolerance=1e-12, info=nm)
  }
})
