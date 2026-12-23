# Fase 2: interpretation tables, plot layer, report truncation/CSV.
# Synthetic objects with known values; plots run on a null device and the
# invisibly returned plotted data are checked against the source tables
# (no graphical snapshots, no recomputation).

mk_risk <- function() {
  h <- climaterisk_hazard("heat", "heat", hazard_id = "heat37", variable = "tmax",
                          threshold = 37, duration = 2)
  prob <- tibble::tibble(
    hazard_id = "heat37",
    stage_id = c("emergence", "flowering", "grain_fill", "maturity"),
    .site_id = "A", n = c(30L, 30L, 30L, 0L), events = c(1L, 8L, 20L, 0L),
    n_invalid = c(0L, 2L, 0L, 5L),
    probability = c(1/30, 8/30, 20/30, NA_real_),
    estimate = c(1/30, 8/30, 20/30, NA_real_),
    se = c(0.033, 0.086, 0.086, NA_real_), mc_se = NA_real_,
    lower = c(0.006, 0.142, 0.488, NA_real_), upper = c(0.167, 0.444, 0.808, NA_real_),
    conf = 0.95, interval_method = "wilson",
    probability_min = c(1/30, 8/32, 20/30, 0), probability_max = c(1/30, 10/32, 20/30, 1),
    small_n = c(FALSE, FALSE, FALSE, TRUE),
    status = c("ok", "ok", "ok", "no_valid_exposure"))
  structure(list(probability = prob,
                 definitions = list(hazard = h, method = "wilson", conf = 0.95),
                 diagnostics = list(n_invalid_exposures = 7L),
                 provenance = list(input_hash = "fixture")),
            class = c("acr_risk", "agriClimateRisk_result"))
}

test_that("interpretation table: reading rules, NA explicit, MC-SE column, pp difference", {
  tab <- climaterisk_table(mk_risk(), threshold = 0.30)
  expect_equal(nrow(tab), 4L)
  expect_true(all(c("estimate", "lower", "upper", "interval_type", "reference",
                    "difference_pp", "mc_se", "n", "status", "reading_rule",
                    "reading") %in% names(tab)))
  expect_equal(tab$reading_rule,
               c("interval_entirely_below_reference", "interval_crosses_reference",
                 "interval_entirely_above_reference", "not_estimable_na"))
  expect_true(is.na(tab$estimate[4]))           # NA never recoded as zero
  expect_equal(tab$difference_pp[3], 100 * (20/30 - 0.30), tolerance = 1e-9)
  expect_true(all(grepl("not a causal effect", tab$reading)))
  expect_true(all(tab$interval_type[1:3] == "confidence_interval"))
  # no declared threshold -> no decision rule applied
  tab0 <- climaterisk_table(mk_risk())
  expect_true(all(tab0$reading_rule[1:3] == "no_declared_reference"))
  expect_error(climaterisk_table(mk_risk(), threshold = 1.5), "lie in")
  expect_error(climaterisk_table(mk_risk(), threshold = c(0.2, 0.3)), "one finite")
  pt <- climaterisk_table(mk_risk(), threshold = 0.3, language = "pt-BR")
  expect_true(any(grepl("nao e efeito causal", pt$reading)))
})

test_that("plot.acr_risk returns plotted data equal to source; zoom/threshold validated", {
  grDevices::pdf(NULL); on.exit(grDevices::dev.off())
  r <- mk_risk()
  out <- plot(r, threshold = 0.30)
  expect_equal(out$estimate, r$probability$probability)
  expect_equal(out$lower, r$probability$lower)
  expect_equal(out$threshold, rep(0.30, 4))
  expect_error(plot(r, threshold = 2), "lie in")
  expect_error(plot(r, type = "bars"), "forest")
  expect_error(plot(r, bogus = 1), "Unknown arguments")
})

test_that("compound table/plot: joint vs independence and conditional denominator", {
  joint <- tibble::tibble(
    .site_id = "A", sowing_key = "02-01", stage_id = c("flowering", "grain_fill"),
    n = c(30L, 30L), compound_events = c(3L, 9L), probability = c(0.1, 0.3),
    se = c(0.055, 0.084), mc_se = NA_real_, lower = c(0.035, 0.167),
    upper = c(0.256, 0.479), conf = 0.95, interval_method = "wilson",
    both_occurred_probability = c(0.1, 0.3),
    expected_both_under_independence = c(0.06, 0.2),
    excess_both_over_independence = c(0.04, 0.1),
    conditional_probability = c(0.375, NA_real_), conditional_n = c(8L, 0L),
    conditional_lower = c(0.137, NA_real_), conditional_upper = c(0.694, NA_real_),
    conditional_definition = "P(compound | first occurred)",
    status = "ok")
  comp <- structure(list(joint_summary = joint, dependence = tibble::tibble(),
                         hazard_ids = c("heat37", "dry7"), relation = "concurrent",
                         cases = tibble::tibble(compound_occurred = TRUE),
                         provenance = list(input_hash = "fixture")),
                    class = c("acr_compound", "agriClimateRisk_result"))
  tab <- climaterisk_table(comp, threshold = 0.2)
  expect_equal(sort(unique(tab$quantity)),
               c("compound_conditional_probability", "compound_joint_probability"))
  expect_true(any(tab$reading_rule == "not_estimable_na"))
  expect_true(any(grepl("expected_both_under_independence=0.2", tab$n_detail)))
  grDevices::pdf(NULL); on.exit(grDevices::dev.off(), add = TRUE)
  out <- plot(comp, threshold = 0.2)
  expect_equal(out$expected_under_independence[1:2], c(0.06, 0.2))
})

test_that("EVA return-level table/plot; non-EVA event errors instead of fabricating", {
  h <- climaterisk_hazard("heat", "heat", hazard_id = "heat37", variable = "tmax",
                          threshold = 37, duration = 2)
  rl <- tibble::tibble(.site_id = "A", variable = "tmax", direction = "above",
    return_period_years = c(5, 20, 100), exceedance_probability = c(.2, .05, .01),
    return_level = c(41.6, 43.3, 45.0), lower = c(40.9, 42.4, 43.6),
    upper = c(42.6, 45.8, 48.0), se = c(.4, .8, 1.1), conf = 0.95,
    n_blocks = 30L, interval_method = "profile_likelihood", status = "ok")
  ev <- structure(list(events = tibble::tibble(), exposure = tibble::tibble(),
                       hazard = h, return_levels = rl,
                       provenance = list(input_hash = "fixture")),
                  class = c("acr_event", "agriClimateRisk_result"))
  tab <- climaterisk_table(ev, threshold = 44)
  expect_equal(tab$unit, rep("degC", 3))
  expect_equal(tab$reading_rule[3], "interval_crosses_reference")
  grDevices::pdf(NULL); on.exit(grDevices::dev.off())
  expect_equal(plot(ev)$return_level, rl$return_level)
  ev2 <- ev; ev2$return_levels <- NULL
  expect_error(climaterisk_table(ev2), "return levels")
  expect_error(plot(ev2, type = "return_level"), "No EVA return levels")
  # zero events: summary means are NA, not 0 (P0 fix)
  ev2$events <- tibble::tibble(duration = integer(), severity = double())
  ev2$exposure <- tibble::tibble(valid_exposure = TRUE)
  s <- summary(ev2)
  expect_true(is.na(s$mean_duration) && is.na(s$mean_severity))
  expect_equal(s$status, "no_events_observed_mean_undefined")
})

test_that("scenario table reads delta vs zero as dispersion, never as CI", {
  ag <- tibble::tibble(.site_id = "A", sowing_key = "02-10", stage_id = NA_character_,
    hazard_id = "heat37", metric = "risk_heat37", n_members = 6L,
    mean_future = 0.75, sd_future = 0.12, mc_se_mean_future = 0.049,
    lower = 0.55, median = 0.76, upper = 0.92,
    interval_method = "member_dispersion_quantiles_not_confidence_interval",
    mean_delta = 0.35, direction = "increase", direction_agreement = 1,
    mc_se_direction_agreement = 0, status = "ok")
  scen <- structure(list(
    ensemble_agreement = ag,
    baseline = tibble::tibble(.site_id = "A", sowing_key = "02-10",
      stage_id = NA_character_, hazard_id = "heat37", metric = "risk_heat37", value = 0.40),
    change = tibble::tibble(.site_id = "A", sowing_key = "02-10", stage_id = NA_character_,
      hazard_id = "heat37", metric = "risk_heat37", baseline_value = 0.40,
      future_value = c(.55, .7, .76, .8, .88, .92), delta = c(.15, .3, .36, .4, .48, .52),
      label = paste0("M", 1:6)),
    provenance = list(input_hash = "fixture")),
    class = c("acr_scenario", "agriClimateRisk_result"))
  tab <- climaterisk_table(scen)
  expect_equal(tab$interval_type, "dispersion_quantiles")
  expect_equal(tab$reference, 0)
  expect_equal(tab$reference_label, "zero_change_reference")
  expect_equal(tab$difference_pp, 35, tolerance = 1e-9)
  expect_true(grepl("not a confidence interval", tab$reading))
  expect_true(is.finite(tab$mc_se))
  grDevices::pdf(NULL); on.exit(grDevices::dev.off())
  out <- plot(scen, type = "ensemble")
  expect_equal(out$median_delta, 0.36, tolerance = 1e-9)
  expect_error(plot(scen, type = "fan"), "Fan plot needs")
  expect_error(plot(scen, threshold = 0.1), "zero change")
})

test_that("uncertainty plots/tables label bootstrap CI vs ensemble dispersion vs sensitivity", {
  mk_unc <- function(method, interval_method) {
    summ <- tibble::tibble(stage_id = c("flowering", "grain_fill"), metric = "probability",
      n_draws = c(1000L, 1000L), mean = c(.27, .67), sd = c(.08, .09),
      mc_se = c(.0025, .0028), lower = c(.14, .49), median = c(.27, .67),
      upper = c(.44, .81), min = 0, max = 1, degenerate = FALSE,
      interval_method = interval_method, status = "ok")
    if (method == "bootstrap") {
      summ$n_cases <- 30L; summ$events <- c(8L, 20L); summ$estimate <- summ$mean
      summ$percentile_lower <- summ$lower; summ$percentile_upper <- summ$upper
    }
    if (method == "ensemble") summ$n_members <- 6L
    draws <- tibble::tibble(draw = rep(1:6, 2),
      stage_id = rep(c("flowering", "grain_fill"), each = 6), metric = "probability",
      value = c(.15, .2, .27, .3, .38, .44, .5, .58, .67, .72, .78, .81))
    structure(list(summary = summ, draws = draws, method = method,
                   diagnostics = list(conf = 0.95),
                   provenance = list(input_hash = "fixture")),
              class = c("acr_uncertainty", "agriClimateRisk_result"))
  }
  grDevices::pdf(NULL); on.exit(grDevices::dev.off())
  b <- mk_unc("bootstrap", "wilson_on_original_counts")
  expect_equal(climaterisk_table(b)$interval_type, rep("confidence_interval", 2))
  expect_equal(nrow(plot(b)), 2L)
  e <- mk_unc("ensemble", "member_dispersion_quantiles_not_confidence_interval")
  expect_equal(climaterisk_table(e)$interval_type, rep("dispersion_quantiles", 2))
  expect_equal(nrow(plot(e, type = "strip")), 12L)
  m <- mk_unc("monte_carlo", "monte_carlo_percentile")
  expect_equal(climaterisk_table(m)$interval_type, rep("sensitivity_dispersion", 2))
})

test_that("forecast reliability table/plots and case-weighted BSS print", {
  rel <- tibble::tibble(stage_id = "flowering", bin = 1:2, bin_lower = c(0, .5),
    bin_upper = c(.5, 1), n = c(20L, 10L), sharpness = c(2/3, 1/3),
    forecast_probability = c(.25, .75), observed_frequency = c(.2, .8),
    lower = c(.08, .49), upper = c(.42, .94))
  fc <- structure(list(
    scores = tibble::tibble(stage_id = c("a", "b"), n_cases = c(100L, 10L),
                            brier_skill_score = c(0.2, NA_real_)),
    reliability = rel,
    roc = tibble::tibble(stage_id = "flowering", threshold = c(1, .5, 0),
      hit_rate = c(0, .8, 1), false_alarm_rate = c(0, .2, 1), auc = 0.8),
    probabilities = tibble::tibble(probability = .5),
    definitions = list(reference = "climatology", fair = TRUE, conf = 0.95),
    provenance = list(input_hash = "fixture")),
    class = c("acr_forecast", "agriClimateRisk_result"))
  tab <- climaterisk_table(fc)
  expect_equal(tab$reference, c(.25, .75))  # calibration reference, declared
  grDevices::pdf(NULL); on.exit(grDevices::dev.off())
  expect_equal(nrow(plot(fc, type = "reliability")), 2L)
  expect_equal(nrow(plot(fc, type = "roc")), 3L)
  out <- capture.output(print(fc))
  expect_true(any(grepl("case-weighted mean Brier skill: 0.200 \\(1/2 strata", out)))
})

test_that("report declares truncation and writes complete CSV; no silent 20-row cut", {
  r <- mk_risk()
  r$probability <- r$probability[rep(1:4, length.out = 30), ]
  r$probability$stage_id <- paste0("stage_", 1:30)
  dir <- tempfile("acr-report-"); dir.create(dir)
  f <- file.path(dir, "rep.md")
  rep <- climaterisk_report(r, format = "md", output_file = f, table_max_rows = 5L)
  txt <- paste(rep$source, collapse = "\n")
  expect_true(grepl("truncated for display: showing 5 of 30 rows", txt, fixed = TRUE))
  expect_true(grepl("Interpretation table", txt, fixed = TRUE))
  expect_true(grepl("heat37", txt, fixed = TRUE))       # hazard listed for acr_risk
  expect_true(grepl("degC", txt, fixed = TRUE))         # with unit
  csv <- rep$table_csv[["risk_probability"]]
  expect_true(file.exists(csv))
  expect_equal(nrow(utils::read.csv(csv)), 30L)         # complete CSV
  expect_equal(nrow(utils::read.csv(rep$table_csv[["interpretation"]])), 30L)
  # render=FALSE: truncation still declared, no files claimed
  rep2 <- climaterisk_report(r, format = "md", render = FALSE, table_max_rows = 5L)
  expect_true(any(grepl("truncated for display", rep2$source)))
  expect_equal(length(rep2$table_csv), 0L)
  # write_table_csv=FALSE with truncation warns explicitly
  expect_warning(climaterisk_report(r, format = "md", output_file = file.path(dir, "r2.md"),
                                    table_max_rows = 5L, write_table_csv = FALSE),
                 "no complete CSV")
  # Inf shows all rows, no truncation note
  rep3 <- climaterisk_report(r, format = "md", render = FALSE, table_max_rows = Inf)
  expect_false(any(grepl("truncated for display", rep3$source)))
  expect_error(climaterisk_report(r, format = "md", render = FALSE, table_max_rows = 0),
               "table_max_rows")
  # formatted cells vary per row (no scalar-recycling of the first value)
  r2 <- mk_risk()
  rep4 <- climaterisk_report(r2, format = "md", render = FALSE)
  txt4 <- paste(rep4$source, collapse = "\n")
  expect_true(grepl("0.033", txt4, fixed = TRUE))
  expect_true(grepl("0.267", txt4, fixed = TRUE))
  expect_true(grepl("0.667", txt4, fixed = TRUE))
})
