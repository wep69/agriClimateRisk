# Fase 3 (1.2.0.9001, post-verification fixes 1.2.0.9002): Bayesian layer
# + new techniques, known-truth tests.

test_that("HDI implementation matches known cases", {
  hdi_beta <- getFromNamespace(".acr_hdi_beta", "agriClimateRisk")
  # Beta(1,1): any interval of width conf is an HDI.
  h <- hdi_beta(1, 1, 0.95)
  expect_equal(diff(h), 0.95, tolerance = 1e-6)
  # Beta(2,2) symmetric unimodal: HDI == equal-tailed interval.
  h2 <- hdi_beta(2, 2, 0.95)
  expect_equal(h2, c(qbeta(0.025, 2, 2), qbeta(0.975, 2, 2)),
               tolerance = 1e-4)
  # Monotone density Beta(1, 9): HDI starts at 0.
  h3 <- hdi_beta(1, 9, 0.95)
  expect_equal(h3[1], 0, tolerance = 1e-6)
  expect_equal(pbeta(h3[2], 1, 9), 0.95, tolerance = 1e-6)
  # Draws HDI on a deterministic uniform grid.
  hdi_draws <- getFromNamespace(".acr_hdi_draws", "agriClimateRisk")
  hd <- hdi_draws(seq(0, 1, length.out = 10001), 0.90)
  expect_equal(diff(hd), 0.90, tolerance = 0.002)
})

test_that("beta-binomial pooling shrinks small-n strata and reports sensitivity", {
  counts <- data.frame(stage_id = c("a", "b", "c", "d"),
                       events = c(1, 6, 3, 0), n = c(20, 20, 20, 15))
  fit <- climaterisk_bayes_risk(counts, threshold = 0.20, draws = 4000)
  expect_s3_class(fit, "acr_bayes")
  expect_true(fit$prior$pooling)
  expect_true(fit$prior$empirical_bayes_declared)
  z <- fit$summary
  expect_true(all(z$interval_type == "posterior_hdi"))
  expect_true(all(z$hdi_lower <= z$posterior_mean &
                  z$posterior_mean <= z$hdi_upper))
  # Shrinkage: posterior mean between raw frequency and prior mean.
  expect_true(all(sign(z$posterior_mean - z$raw_frequency) ==
                  sign(fit$prior$mu - z$raw_frequency) |
                  z$posterior_mean == z$raw_frequency))
  expect_true(all(z$shrinkage_weight > 0 & z$shrinkage_weight < 1))
  # At least two sensitivity priors, incl. kappa/2 and 2*kappa.
  labs <- unique(fit$sensitivity$prior_label)
  expect_true(all(c("pooled_kappa_half", "pooled_kappa_double",
                    "jeffreys_no_pooling", "uniform_no_pooling") %in% labs))
  # Draw-based P(p>threshold) agrees with exact beta value within MC error.
  expect_true(all(abs(z$prob_above_threshold -
                      z$prob_above_threshold_exact) < 4 * z$mc_se + 0.01))
  expect_true(all(z$pd >= 0.5 & z$pd <= 1))
  expect_true(all(z$prob_rope >= 0 & z$prob_rope <= 1))
  expect_true(all(z$reading %in% c("above_rope", "below_rope",
                                   "inconclusive_vs_rope")))
  # Caller RNG preserved.
  set.seed(42); before <- .Random.seed
  invisible(climaterisk_bayes_risk(counts, draws = 1000))
  expect_identical(.Random.seed, before)
})

test_that("homogeneous strata do not collapse kappa/HDI (EB guardrail)", {
  counts <- data.frame(stage_id = paste0("s", 1:6), events = rep(1, 6),
                       n = rep(20, 6))
  fit <- climaterisk_bayes_risk(counts, draws = 1000)
  expect_lt(fit$prior$kappa, 1000)
  expect_true(all(fit$summary$hdi_upper - fit$summary$hdi_lower > 0.05))
  expect_match(fit$prior$hyperprior, "Normal")
})

test_that("bayes guardrails: NA, n<1, events>n error; single stratum warns", {
  expect_error(climaterisk_bayes_risk(
    data.frame(events = c(1, NA), n = c(10, 10))), "NA in events/n")
  expect_error(climaterisk_bayes_risk(
    data.frame(events = 0, n = 0)), "n >= 1")
  expect_error(climaterisk_bayes_risk(
    data.frame(events = 11, n = 10)), "events must lie")
  expect_warning(fit <- climaterisk_bayes_risk(
    data.frame(stage_id = "flowering", events = 3, n = 20), draws = 1000),
    "Single stratum")
  expect_false(fit$prior$pooling)
  expect_match(fit$prior$used, "no_pooling")
  expect_gte(length(unique(fit$sensitivity$prior_label)), 2)
  # Fixed prior declared by user.
  fit2 <- climaterisk_bayes_risk(
    data.frame(events = c(1, 5), n = c(20, 20)), prior = "fixed",
    prior_mu = 0.15, prior_kappa = 10, draws = 1000)
  expect_equal(fit2$prior$mu, 0.15)
  expect_error(climaterisk_bayes_risk(
    data.frame(events = 1, n = 10), prior = "fixed"), "prior_mu")
})

test_that("MC-SE floor 1/B is applied and flagged at p = 0/1", {
  counts <- data.frame(stage_id = c("a", "b"), events = c(0, 40),
                       n = c(40, 40))
  fit <- climaterisk_bayes_risk(counts, threshold = 0.5, prior = "uniform",
                                draws = 2000)
  z <- fit$summary
  expect_true(all(z$mc_se >= 1 / 2000))
  expect_true(any(z$mc_se_floored))
})

test_that("climaterisk_table keeps posterior HDI distinct from CI", {
  counts <- data.frame(stage_id = c("a", "b", "c"), events = c(1, 6, 3),
                       n = c(20, 20, 20))
  fit <- climaterisk_bayes_risk(counts, draws = 2000)
  tab <- climaterisk_table(fit)
  expect_true(all(tab$interval_type == "posterior_hdi"))
  expect_true(all(grepl("posterior_hdi", tab$interval_method)))
  expect_true(all(grepl("not a p-value", tab$n_detail)))
  expect_true(all(grepl("credible interval; not a confidence interval",
                        tab$reading)))
  pdf(NULL); on.exit(dev.off())
  plotted <- plot(fit)
  expect_true(all(plotted$interval_type == "posterior_hdi"))
  expect_true(all(plotted$rope_lower <= plotted$threshold &
                  plotted$threshold <= plotted$rope_upper))
})

test_that("non-stationary GEV recovers trend sign and PER definition holds", {
  set.seed(11)
  years <- 1980:2024
  # GEV-ish maxima with location trend via inverse CDF (xi = 0.1).
  u <- runif(length(years))
  mu <- 34 + 0.06 * (years - 1980)
  x <- mu + 2 / 0.1 * ((-log(u))^(-0.1) - 1)
  fit <- climaterisk_extremes_trend(x, covariate = years,
                                    return_periods = c(10, 20),
                                    horizon = 20, bootstrap = 99)
  expect_s3_class(fit, "acr_extremes_trend")
  expect_gt(fit$parameters$estimate[2], 0)
  expect_true(fit$lr_test$p_value >= 0 && fit$lr_test$p_value <= 1)
  expect_equal(fit$lr_test$df, 1)
  # With an upward trend, cumulative horizon risk exceeds stationary and
  # the PER-type level exceeds the evaluation return level.
  h <- fit$horizon
  expect_true(all(h$cumulative_exceedance_probability >
                  h$stationary_cumulative_probability))
  expect_true(all(h$per_type_level > fit$return_levels$return_level))
  expect_true(all(grepl("not the Bayesian predictive PER", h$per_definition)))
  expect_true(all(is.finite(fit$return_levels$lower)))
  expect_error(climaterisk_extremes_trend(x[1:15], covariate = years[1:15]),
               "min_years")
  expect_warning(climaterisk_extremes_trend(x[1:25], covariate = years[1:25],
                                            bootstrap = 0),
                 "Short series")
})

test_that("POT declusters runs and reports threshold stability", {
  set.seed(12)
  daily <- 30 + rexp(365 * 20, rate = 1 / 2.5)
  # Plant a 5-day heatwave: one cluster, not five events.
  daily[1000:1004] <- c(44, 46, 45, 44.5, 43)
  fit <- climaterisk_pot(daily, threshold = 40, decluster_gap = 3,
                         return_periods = c(10, 20), bootstrap = 99)
  expect_s3_class(fit, "acr_pot")
  expect_lt(fit$diagnostics$n_clusters, fit$diagnostics$n_exceedances)
  expect_true(max(fit$clusters$cluster_maximum) >= 46)
  expect_true(all(c("xi", "sigma_star", "reference_return_level") %in%
                  names(fit$stability)))
  expect_true(all(fit$return_levels$return_level > 40))
  dec <- getFromNamespace(".acr_decluster", "agriClimateRisk")(
    c(0, 10, 11, 0, 0, 12, 0, 0, 0, 13), threshold = 5, gap = 2)
  # gap=2: clusters {10,11}, {12} separated by 2 non-exceedances? diff idx
  # 6-3=3 > gap+1=3 is FALSE, so same cluster; {13} diff 10-6=4 > 3 new.
  expect_equal(length(dec$maxima), 2)
  expect_error(climaterisk_pot(daily, threshold = 200), "cluster")
})

test_that("copula dependence: joint > independence, tail dependence reported", {
  set.seed(13)
  n <- 400
  # Gumbel-like upper-tail dependence via shared exponential shock.
  shock <- rexp(n)
  x <- shock + rnorm(n, 0, 0.4)
  y <- shock + rnorm(n, 0, 0.4)
  fit <- suppressWarnings(climaterisk_dependence(x, y, quantile = 0.90,
                                                 bootstrap = 99))
  expect_s3_class(fit, "acr_dependence")
  expect_equal(nrow(fit$families), 4)
  expect_equal(sum(fit$families$aic_weight), 1, tolerance = 1e-8)
  lam <- fit$families$lambda_upper
  names(lam) <- fit$families$family
  expect_equal(unname(lam[c("gaussian", "frank", "clayton")]), c(0, 0, 0))
  expect_gt(lam[["gumbel"]], 0)
  expect_gt(fit$joint$estimate[1], fit$joint$estimate[3]) # > independence
  expect_gt(fit$joint$increment_over_independence[1], 0)
  expect_true(is.finite(fit$joint$lower[1]))
  # Known truth: independence data, joint approx (1-q)^2.
  set.seed(14)
  xi <- rnorm(2000); yi <- rnorm(2000)
  fit_i <- suppressWarnings(climaterisk_dependence(xi, yi, quantile = 0.90,
                                                   bootstrap = 0))
  expect_lt(abs(fit_i$joint$estimate[2] - 0.01), 0.01)
  expect_error(climaterisk_dependence(rnorm(10), rnorm(10)), "20 pairs")
})

test_that("conformal: coverage near target, group fallback declared", {
  set.seed(15)
  mk <- function(n, stage, split, sd) {
    p <- rnorm(n, 30, 2)
    data.frame(prediction = p, outcome = p + rnorm(n, 0, sd),
               group = stage, split = split)
  }
  cal <- rbind(mk(200, "flowering", "calibration", 1),
               mk(200, "grain_fill", "calibration", 3),
               mk(5, "rare_stage", "calibration", 1))
  tst <- rbind(mk(200, "flowering", "test", 1),
               mk(200, "grain_fill", "test", 3),
               mk(50, "rare_stage", "test", 1))
  expect_warning(fit <- climaterisk_conformal(rbind(cal, tst), alpha = 0.10),
                 "pooled quantile")
  cov <- fit$coverage
  overall <- cov$empirical_coverage[cov$group == "overall"]
  expect_gt(overall, 0.84); expect_lt(overall, 0.96)
  # Group intervals adapt: grain_fill (sd 3) wider than flowering (sd 1).
  w <- tapply(fit$intervals$half_width, fit$intervals$group, mean)
  expect_gt(w[["grain_fill"]], 2 * w[["flowering"]])
  expect_true(all(fit$intervals$quantile_source[fit$intervals$group == "rare_stage"] ==
                  "pooled_fallback"))
  expect_match(fit$diagnostics$guarantee, "exchangeability")
  expect_error(climaterisk_conformal(rbind(cal, tst), method = "weighted"),
               "declared decay")
})

test_that("weighted conformal runs with declared decay and time", {
  set.seed(16)
  n_cal <- 150; n_tst <- 50
  cal <- data.frame(prediction = 0, outcome = rnorm(n_cal), group = "a",
                    split = "calibration", time = seq_len(n_cal))
  tst <- data.frame(prediction = 0, outcome = rnorm(n_tst), group = "a",
                    split = "test", time = n_cal + seq_len(n_tst))
  fit <- climaterisk_conformal(rbind(cal, tst), alpha = 0.10,
                               method = "weighted", decay = 0.99)
  expect_true(all(is.finite(fit$intervals$half_width)))
  expect_gt(fit$coverage$empirical_coverage[1], 0.75)
})

test_that("Hawkins-Sutton partition: fractions sum to 1, negatives kept", {
  set.seed(17)
  grid <- expand.grid(period = c("2030s", "2050s"),
                      scenario = c("ssp245", "ssp585"),
                      model = paste0("GCM", 1:5), member = 1:4)
  # Strong scenario + model effects, no interaction: interaction component
  # should be near/ below zero and must not be truncated.
  mo_eff <- c(GCM1 = -0.06, GCM2 = -0.03, GCM3 = 0, GCM4 = 0.03, GCM5 = 0.06)
  grid$value <- 0.25 + 0.10 * (grid$scenario == "ssp585") +
    mo_eff[grid$model] + rnorm(nrow(grid), 0, 0.02)
  fit <- suppressWarnings(climaterisk_partition(grid))
  z <- fit$components
  for (per in unique(z$period))
    expect_equal(sum(z$fraction[z$period == per]), 1, tolerance = 1e-8)
  sc <- z$fraction[z$component == "scenario"]
  expect_true(all(sc > 0.3))
  expect_true(all(z$status[z$variance_component < 0] ==
                  "negative_component_not_truncated"))
  # Unbalanced design errors instead of silent reweighting.
  expect_error(climaterisk_partition(grid[-1, ]), "Unbalanced")
  # Single scenario: NA component with declared status, not zero.
  fit1 <- suppressWarnings(climaterisk_partition(
    grid[grid$scenario == "ssp245", ]))
  row_sc <- fit1$components[fit1$components$component == "scenario", ]
  expect_true(all(is.na(row_sc$variance_component)))
  expect_true(all(row_sc$status == "single_scenario_not_estimable"))
})

test_that("storylines carry no probability and refuse probability input", {
  set.seed(18)
  d <- data.frame(storyline = rep(c("hot_dry", "warm_wet"), each = 15),
                  period = "2050s",
                  value = c(rnorm(15, 0.45, 0.05), rnorm(15, 0.25, 0.04)))
  fit <- climaterisk_storylines(d)
  # 1.2.0.9002 decision: no probability column at all (the all-NA marker
  # column was removed); the mode column carries the declaration.
  expect_false("probability_attributed" %in% names(fit$summary))
  expect_false(any(c("probability", "weight", "weights") %in%
                     names(fit$summary)))
  expect_true(all(fit$summary$mode == "storyline_conditional_no_probability"))
  expect_gt(fit$summary$median[fit$summary$storyline == "hot_dry"],
            fit$summary$median[fit$summary$storyline == "warm_wet"])
  d$probability <- 0.5
  expect_error(climaterisk_storylines(d), "no probability")
})

test_that("QDM preserves the signal; QM distorts it and warns", {
  set.seed(19)
  obs <- rnorm(4000, 30, 2); mh <- rnorm(4000, 28, 2.4)
  mf <- rnorm(4000, 31, 2.8)  # mean signal +3, variance grows
  qdm <- climaterisk_bias_adjust(obs, mh, mf, method = "qdm",
                                 validate_split = TRUE)
  mean_row <- qdm$signal[qdm$signal$quantity == "mean", ]
  expect_lt(abs(mean_row$signal_distortion), 0.05)
  expect_true(qdm$settings$trend_preserving)
  expect_true(!is.null(qdm$validation))
  expect_match(qdm$diagnostics$limitation, "compound")
  expect_warning(qm <- climaterisk_bias_adjust(obs, mh, mf, method = "qm"),
                 "does NOT preserve")
  expect_false(qm$settings$trend_preserving)
  qm_mean <- qm$signal[qm$signal$quantity == "mean", ]
  expect_lt(qm_mean$signal_after_adjustment,
            mean_row$signal_after_adjustment - 0.2)
  cdft <- climaterisk_bias_adjust(obs, mh, mf, method = "cdft")
  expect_true(all(is.finite(cdft$adjusted)))
  # Qualified label: CDF-t preservation is partial/measured, not total.
  expect_equal(cdft$settings$trend_preservation,
               "cdft_partial_signal_preservation_measured_in_signal")
  expect_equal(cdft$diagnostics$trend_preservation,
               cdft$settings$trend_preservation)
  expect_match(cdft$diagnostics$trend_preservation_note, "partially")
  expect_equal(qdm$settings$trend_preservation,
               "qdm_preserves_quantile_delta_by_construction")
  expect_equal(qm$settings$trend_preservation, "qm_not_trend_preserving")
  expect_error(climaterisk_bias_adjust(c(obs, NA), mh, mf), "NA")
})

test_that("regression (found 2026-12-23): brms family is stats::binomial, not brms::", {
  # brms does not export binomial(); climaterisk_bayes_brms() called
  # brms::binomial() and errored before sampling whenever brms was
  # present (found in PC validation of 1.2.0.9004; the VM without
  # brms only exercised the instructive error). Static guard on the
  # deparsed body so this fails even where brms is absent; the
  # end-to-end test below covers the brms-present path.
  body_txt <- paste(deparse(body(climaterisk_bayes_brms)), collapse = "\n")
  expect_false(grepl("brms::binomial", body_txt, fixed = TRUE))
  expect_true(grepl("stats::binomial", body_txt, fixed = TRUE))
})

test_that("brms layer: instructive error without brms; skip otherwise", {
  counts <- data.frame(stage_id = rep(c("a", "b"), each = 4),
                       events = c(1, 2, 3, 2, 0, 1, 1, 2), n = rep(20, 8))
  if (!requireNamespace("brms", quietly = TRUE)) {
    expect_error(climaterisk_bayes_brms(counts, group = "stage_id"),
                 "optional package brms")
  } else {
    skip_if_not_installed("brms")
    fit <- climaterisk_bayes_brms(counts, group = "stage_id",
                                  chains = 2, iter = 1000)
    expect_s3_class(fit, "acr_bayes_brms")
    expect_equal(sort(unique(fit$summary$prior_scale)), c(1, 2.5))
    expect_true(all(c("max_rhat", "divergences") %in% names(fit$diagnostics)))
  }
})

test_that("fase3 plots return auditable data", {
  pdf(NULL); on.exit(dev.off())
  set.seed(20)
  years <- 1985:2024
  e <- climaterisk_extremes_trend(34 + 0.05 * (years - 1985) + rnorm(40, 0, 1.8),
                                  covariate = years, bootstrap = 0,
                                  return_periods = 20, horizon = 10)
  expect_true(all(c("covariate", "mu", "return_level") %in% names(plot(e))))
  p <- climaterisk_pot(30 + rexp(365 * 10, 1 / 2.5),
                       threshold_quantile = 0.98, bootstrap = 0)
  expect_true("sigma_star" %in% names(plot(p)))
  expect_true("return_level" %in% names(plot(p, type = "return_level")))
  d <- suppressWarnings(climaterisk_dependence(rnorm(80), rnorm(80),
                                               bootstrap = 0))
  expect_true(all(c("u", "v") %in% names(plot(d))))
  expect_true("estimate" %in% names(plot(d, type = "joint")))
  expect_error(plot(d, type = "bogus"), "type")
})

test_that("post-verification: table reading is Bayes-vs-ROPE, not point threshold", {
  # Verifier example: 460/2000, threshold 0.20, ROPE +/-0.02. The HDI lies
  # entirely above the point threshold but overlaps the ROPE, so the Bayes
  # reading is inconclusive and the table must not say "entirely above".
  expect_warning(
    fit <- climaterisk_bayes_risk(
      data.frame(stage_id = "flowering", events = 460, n = 2000),
      threshold = 0.20, rope_delta = 0.02, draws = 4000),
    "Single stratum")
  expect_equal(fit$summary$reading, "inconclusive_vs_rope")
  expect_gt(fit$summary$hdi_lower, 0.20)
  expect_lt(fit$summary$hdi_lower, 0.22)
  tab <- climaterisk_table(fit)
  expect_equal(tab$reading_rule, "inconclusive_vs_rope")
  expect_false(grepl("entirely_above|entirely_below", tab$reading_rule))
  expect_match(tab$reading, "inconclusive_vs_rope")
  expect_match(tab$reading, "Do not read as entirely above/below")
  expect_match(tab$n_detail, "bayes_reading=inconclusive_vs_rope")
  tab_pt <- climaterisk_table(fit, language = "pt-BR")
  expect_equal(tab_pt$reading_rule, "inconclusive_vs_rope")
  expect_match(tab_pt$reading, "Nao ler como inteiramente acima/abaixo")
  # A clearly-above case keeps the strong three-way reading.
  expect_warning(
    fit2 <- climaterisk_bayes_risk(
      data.frame(stage_id = "flowering", events = 600, n = 2000),
      threshold = 0.20, rope_delta = 0.02, draws = 4000),
    "Single stratum")
  expect_equal(climaterisk_table(fit2)$reading_rule, "above_rope")
  expect_match(climaterisk_table(fit2)$reading, "entirely above the ROPE")
})

test_that("post-verification: partition sum <= 0 declares undefined fraction", {
  # Pure interaction checkerboard, no member noise: components
  # -200 / -200 / +400 / 0, sum exactly 0.
  grid <- expand.grid(period = "2050s", scenario = c("s1", "s2"),
                      model = c("m1", "m2"), member = 1:2)
  grid$value <- ifelse(xor(grid$scenario == "s2", grid$model == "m2"),
                       -10, 10)
  warns <- character()
  fit <- withCallingHandlers(
    climaterisk_partition(grid),
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
  z <- fit$components
  expect_equal(z$total_variance_components_sum, rep(0, 4))
  expect_true(all(is.na(z$fraction)))
  expect_false(any(z$status == "ok"))
  expect_true(all(grepl("fraction_undefined_nonpositive_component_sum",
                        z$status)))
  expect_true(any(grepl("fraction_undefined_nonpositive_component_sum",
                        warns)))
  expect_match(fit$diagnostics$note, "fraction_undefined")
})

test_that("post-verification: CDF-t measured preservation is partial (~85%)", {
  # Verifier location-scale case: mean signal +3, CDF-t theoretical
  # adjusted signal about 2.56 (not a defect; the label must not promise
  # total preservation). Estimator unchanged.
  set.seed(20261223)
  obs <- rnorm(20000, 25, 2); mh <- rnorm(20000, 27, 3)
  mf <- rnorm(20000, 30, 3.6)
  cdft <- climaterisk_bias_adjust(obs, mh, mf, method = "cdft")
  mean_row <- cdft$signal[cdft$signal$quantity == "mean", ]
  expect_gt(mean_row$preservation_ratio, 0.75)
  expect_lt(mean_row$preservation_ratio, 0.95)
  expect_lt(mean_row$signal_distortion, 0)
  expect_match(cdft$diagnostics$trend_preservation_note, "85%")
  pdf(NULL); on.exit(dev.off())
  plotted <- plot(cdft)
  expect_true("preservation_ratio" %in% names(plotted))
})
