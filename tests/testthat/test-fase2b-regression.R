# Fase 2 post-verification regressions (1.1.0.9002): heatmap stage x year,
# honest CSV claims, threshold plumbing/validation, full-key matching,
# decompose stratum/status, small MC-SE formatting.

mk_heat_risk <- function() {
  h <- climaterisk_hazard("heat", "heat", hazard_id = "heat37", variable = "tmax",
                          threshold = 37, duration = 2)
  exposure <- tibble::tibble(
    .site_id = "A", year = rep(2001:2003, each = 2),
    sowing_id = rep(c("2001-02-01", "2002-02-01", "2003-02-01"), each = 2),
    stage_id = rep(c("flowering", "grain_fill"), 3),
    valid_exposure = c(TRUE, TRUE, TRUE, FALSE, TRUE, TRUE))
  events <- tibble::tibble(
    .site_id = "A", year = c(2001L, 2003L),
    sowing_id = c("2001-02-01", "2003-02-01"),
    stage_id = c("flowering", "grain_fill"))
  ev <- structure(list(events = events, exposure = exposure, hazard = h,
                       return_levels = NULL,
                       provenance = list(input_hash = "fixture")),
                  class = c("acr_event", "agriClimateRisk_result"))
  prob <- tibble::tibble(hazard_id = "heat37",
                         stage_id = c("flowering", "grain_fill"), .site_id = "A",
                         n = c(3L, 2L), events = c(1L, 1L), n_invalid = c(0L, 1L),
                         probability = c(1/3, 1/2), lower = c(.06, .09),
                         upper = c(.79, .91), conf = 0.95,
                         interval_method = "wilson", status = "ok")
  structure(list(probability = prob, source_event = ev,
                 definitions = list(hazard = h, method = "wilson", conf = 0.95),
                 provenance = list(input_hash = "fixture")),
            class = c("acr_risk", "agriClimateRisk_result"))
}

test_that("heatmap stage x year: 0/1 cells, NA explicit, fixed scale, audit return", {
  grDevices::pdf(NULL); on.exit(grDevices::dev.off())
  r <- mk_heat_risk()
  cells <- plot(r, type = "heatmap")
  expect_equal(nrow(cells), 6L)
  cell <- function(st, yr) cells[cells$stage_id == st & cells$year == yr, ]
  expect_equal(cell("flowering", 2001)$value, 1)
  expect_equal(cell("flowering", 2002)$value, 0)
  expect_true(is.na(cell("grain_fill", 2002)$value))       # invalid, not zero
  expect_equal(cell("grain_fill", 2002)$status, "no_valid_exposure_na")
  expect_equal(cell("grain_fill", 2002)$n_invalid, 1L)
  expect_equal(cell("grain_fill", 2003)$value, 1)
  # same heatmap from the event object; threshold is not silently ignored
  expect_equal(plot(r$source_event, type = "heatmap")$value, cells$value)
  expect_error(plot(r, type = "heatmap", threshold = 0.3), "fixed \\[0,1\\]")
  expect_error(plot(r, type = "bars"), "heatmap")
  # no stored source event -> declared error, no fabricated cells
  r2 <- r; r2$source_event <- NULL
  expect_error(plot(r2, type = "heatmap"), "source event")
})

test_that("report with write_table_csv=FALSE / render=FALSE never claims a CSV", {
  r <- mk_heat_risk()
  r$probability <- r$probability[rep(1:2, length.out = 30), ]
  r$probability$stage_id <- paste0("stage_", 1:30)
  dir <- tempfile("acr-report-"); dir.create(dir)
  rep <- suppressWarnings(climaterisk_report(
    r, format = "md", output_file = file.path(dir, "rep.md"),
    table_max_rows = 5L, write_table_csv = FALSE))
  txt <- paste(rep$source, collapse = "\n")
  expect_true(grepl("truncated for display: showing 5 of 30 rows", txt, fixed = TRUE))
  expect_false(grepl("is in the CSV", txt, fixed = TRUE))
  expect_false(grepl("written beside the report", txt, fixed = TRUE))
  expect_true(grepl("is NOT in a CSV (write_table_csv=FALSE", txt, fixed = TRUE))
  expect_true(grepl("report$tables$interpretation", txt, fixed = TRUE))
  expect_equal(length(rep$table_csv), 0L)
  expect_equal(nrow(rep$tables$interpretation), 30L)       # complete table kept
  rep2 <- climaterisk_report(r, format = "md", render = FALSE, table_max_rows = 5L)
  txt2 <- paste(rep2$source, collapse = "\n")
  expect_false(grepl("is in the CSV", txt2, fixed = TRUE))
  expect_true(grepl("render=FALSE, so no CSV was written", txt2, fixed = TRUE))
  # pt-BR wording is equally honest
  rep3 <- suppressWarnings(climaterisk_report(
    r, format = "md", language = "pt-BR", output_file = file.path(dir, "rep3.md"),
    table_max_rows = 5L, write_table_csv = FALSE))
  txt3 <- paste(rep3$source, collapse = "\n")
  expect_true(grepl("NAO esta em CSV", txt3, fixed = TRUE))
  expect_false(grepl("esta no CSV", txt3, fixed = TRUE))
})

test_that("report threshold reaches the interpretation table; forecast threshold is used", {
  r <- mk_heat_risk()
  rep <- climaterisk_report(r, format = "md", render = FALSE, threshold = 0.40)
  tab <- rep$tables$interpretation
  expect_equal(tab$reference, rep(0.40, nrow(tab)))
  expect_equal(tab$reference_label, rep("user_declared_threshold", nrow(tab)))
  expect_equal(rep$threshold, 0.40)
  # invalid probability threshold propagates as an error, not a footnote
  expect_error(climaterisk_report(r, format = "md", render = FALSE, threshold = 2),
               "lie in")
  expect_error(climaterisk_report(r, format = "md", render = FALSE,
                                  threshold = c(.2, .3)), "one finite")

  rel <- tibble::tibble(stage_id = "flowering", bin = 1:2, bin_lower = c(0, .5),
    bin_upper = c(.5, 1), n = c(20L, 10L), sharpness = c(2/3, 1/3),
    forecast_probability = c(.25, .75), observed_frequency = c(.2, .8),
    lower = c(.08, .49), upper = c(.42, .94))
  fc <- structure(list(scores = tibble::tibble(stage_id = "a", n_cases = 30L,
                                               brier_skill_score = 0.2),
                       reliability = rel, roc = tibble::tibble(),
                       definitions = list(reference = "climatology", fair = TRUE,
                                          conf = 0.95),
                       provenance = list(input_hash = "fixture")),
                  class = c("acr_forecast", "agriClimateRisk_result"))
  tab0 <- climaterisk_table(fc)
  expect_equal(tab0$reference, c(.25, .75))                  # calibration default
  tab1 <- climaterisk_table(fc, threshold = 0.5)             # declared: used
  expect_equal(tab1$reference, c(.5, .5))
  expect_equal(tab1$reference_label, rep("user_declared_threshold", 2))
  expect_true(all(grepl("mean_forecast_probability=", tab1$n_detail)))
  repf <- climaterisk_report(fc, format = "md", render = FALSE, threshold = 0.5)
  expect_equal(repf$tables$interpretation$reference, c(.5, .5))
})

test_that("decompose table/plot keep sowing_key and full status", {
  summ <- tibble::tibble(
    .site_id = "A", sowing_key = c("01-10", "02-10"), stage_id = NA_character_,
    hazard_id = "heat37", metric = "risk_heat37", source = "gcm",
    n_members = 6L, n_groups = 3L,
    between_fraction_corrected = c(0.4, NA_real_),
    between_fraction_jackknife_se = c(2.5, NA_real_),
    status = c("jackknife_se_few_groups",
               "not_estimable_single_group_or_no_within_df"))
  u <- structure(list(summary = summ, draws = NULL, method = "decompose",
                      diagnostics = list(conf = 0.95),
                      provenance = list(input_hash = "fixture")),
                 class = c("acr_uncertainty", "agriClimateRisk_result"))
  tab <- climaterisk_table(u)
  expect_true(grepl("sowing_key=01-10", tab$stratum[1], fixed = TRUE))
  expect_true(grepl("sowing_key=02-10", tab$stratum[2], fixed = TRUE))
  expect_equal(length(unique(tab$stratum)), 2L)              # no collision
  grDevices::pdf(NULL); on.exit(grDevices::dev.off())
  out <- plot(u)
  expect_equal(out$sowing_key, c("01-10", "02-10"))
  expect_equal(out$status, summ$status)                      # never truncated
  expect_equal(out$jackknife_se[1], 2.5)                     # exact SE returned
  expect_error(plot(u, threshold = 0.3), "not used")
})

test_that("scenario strip matches members by hazard_id; fan subsets baseline with warning", {
  ag <- tibble::tibble(
    .site_id = "A", sowing_key = "02-10", stage_id = "flowering",
    hazard_id = c("heat37", "dry7"), metric = "risk", n_members = 2L,
    mean_future = c(.5, .2), sd_future = .1, mc_se_mean_future = .07,
    lower = c(.4, .1), median = c(.5, .2), upper = c(.6, .3),
    mean_delta = c(.3, -.1), direction = c("increase", "decrease"),
    direction_agreement = 1, mc_se_direction_agreement = 0, status = "ok")
  ch <- tibble::tibble(
    .site_id = "A", sowing_key = "02-10", stage_id = "flowering",
    hazard_id = rep(c("heat37", "dry7"), each = 2), metric = "risk",
    baseline_value = rep(c(.2, .3), each = 2),
    future_value = c(.4, .6, .1, .3), delta = c(.2, .4, -.2, 0),
    label = rep(c("M1", "M2"), 2))
  base <- tibble::tibble(.site_id = "A", sowing_key = "02-10",
                         stage_id = "flowering", hazard_id = c("heat37", "dry7"),
                         metric = "risk", value = c(.2, .3))
  scen <- structure(list(ensemble_agreement = ag, baseline = base, change = ch,
                         provenance = list(input_hash = "fixture")),
                    class = c("acr_scenario", "agriClimateRisk_result"))
  grDevices::pdf(NULL); on.exit(grDevices::dev.off())
  out <- plot(scen, type = "ensemble")
  mem <- attr(out, "members")
  expect_equal(mem$delta[mem$hazard_id == "heat37"], c(.2, .4))
  expect_equal(mem$delta[mem$hazard_id == "dry7"], c(-.2, 0))
  expect_equal(out$hazard_id, c("heat37", "dry7"))

  # fan: baseline carries an extra completion metric that must not be drawn
  chf <- tibble::tibble(.site_id = "A", sowing_key = rep(c("01-10", "02-10", "03-10"), 2),
    stage_id = NA_character_, hazard_id = "heat37", metric = "risk_heat37",
    baseline_value = .2, future_value = c(.3, .4, .5, .35, .45, .55),
    delta = c(.1, .2, .3, .15, .25, .35), label = rep(c("M1", "M2"), each = 3))
  basef <- tibble::tibble(.site_id = "A",
    sowing_key = rep(c("01-10", "02-10", "03-10"), 2), stage_id = NA_character_,
    hazard_id = "heat37", metric = rep(c("risk_heat37", "completion_probability"), each = 3),
    value = c(.2, .25, .3, .95, .95, .95))
  scenf <- structure(list(ensemble_agreement = ag[1, ], baseline = basef,
                          change = chf, provenance = list(input_hash = "fixture")),
                     class = c("acr_scenario", "agriClimateRisk_result"))
  expect_warning(fan <- plot(scenf, type = "fan"), "baseline subset")
  expect_equal(fan$baseline_value, c(.2, .25, .3))           # risk baseline only
})

test_that("uncertainty threshold outside [0,1] errors on probability scale (table and plot)", {
  summ <- tibble::tibble(stage_id = c("flowering", "grain_fill"), metric = "probability",
    n_draws = 1000L, n_cases = 30L, events = c(8L, 20L),
    estimate = c(.27, .67), mean = c(.27, .67), sd = c(.08, .09),
    mc_se = c(.0025, .0028), lower = c(.14, .49), median = c(.27, .67),
    upper = c(.44, .81), percentile_lower = c(.14, .49),
    percentile_upper = c(.44, .81), interval_method = "wilson_on_original_counts",
    status = "ok")
  draws <- tibble::tibble(stage_id = rep(c("flowering", "grain_fill"), each = 3),
                          metric = "probability",
                          value = c(.2, .27, .35, .6, .67, .75))
  b <- structure(list(summary = summ, draws = draws, method = "bootstrap",
                      diagnostics = list(conf = 0.95),
                      provenance = list(input_hash = "fixture")),
                 class = c("acr_uncertainty", "agriClimateRisk_result"))
  expect_error(climaterisk_table(b, threshold = 2), "lie in")
  grDevices::pdf(NULL); on.exit(grDevices::dev.off())
  expect_error(plot(b, threshold = 2), "lie in")
  expect_error(plot(b, type = "strip", threshold = -0.1), "lie in")
  out <- plot(b, type = "strip", threshold = 0.3)
  expect_equal(unique(out$threshold), 0.3)                   # drawn and labelled
  tab <- climaterisk_table(b, threshold = 0.3)
  expect_equal(tab$unit, rep("probability", 2))
  expect_equal(tab$difference_pp, 100 * (c(.27, .67) - 0.3), tolerance = 1e-9)
  # non-probability metric: threshold beyond 1 is legitimate and used
  summ2 <- summ; summ2$metric <- "yield"; summ2$estimate <- c(4.2, 5.1)
  summ2$mean <- summ2$estimate; summ2$lower <- c(3.8, 4.6); summ2$upper <- c(4.6, 5.6)
  summ2$n_members <- 6L
  e <- structure(list(summary = summ2, draws = NULL, method = "ensemble",
                      diagnostics = list(conf = 0.95),
                      provenance = list(input_hash = "fixture")),
                 class = c("acr_uncertainty", "agriClimateRisk_result"))
  tabe <- climaterisk_table(e, threshold = 4.5)
  expect_equal(tabe$reference, c(4.5, 4.5))
  expect_equal(tabe$unit, rep("metric", 2))
  expect_true(all(is.na(tabe$difference_pp)))
})

test_that("small mc_se/se never display as 0.000 in the report", {
  expect_equal(agriClimateRisk:::.acr_format_cell(0.0004, "mc_se"), "0.0004")
  expect_equal(agriClimateRisk:::.acr_format_cell(0.00004, "mc_se"), "4e-05")
  expect_equal(agriClimateRisk:::.acr_format_cell(0, "mc_se"), "0.000")
  expect_equal(agriClimateRisk:::.acr_format_cell(0.267, "probability"), "0.267")
  r <- mk_heat_risk()
  r$probability$mc_se <- 0.0004
  r$probability$se <- 0.0004
  rep <- climaterisk_report(r, format = "md", render = FALSE)
  txt <- paste(rep$source, collapse = "\n")
  expect_true(grepl("0.0004", txt, fixed = TRUE))
})
