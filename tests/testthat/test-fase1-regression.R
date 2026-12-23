# Fase 1 (1.0.0.9001) regression tests: one block per proven blocker B1-B8
# from the 1.0.0 evaluation, each with known truth.  These tests fail on
# 1.0.0 by construction (ensemble n_draws=1, bootstrap estimand swap,
# degenerate percentile interval, destroyed pairing, pooled EVA without
# return levels, partial-year denominator, null-biased decompose, compound
# without dependence inference).


# Assert at least one warning matching `pattern`, muffling all warnings.
expect_warning_matching <- function(expr, pattern) {
  msgs <- character()
  withCallingHandlers(expr, warning = function(w) {
    msgs <<- c(msgs, conditionMessage(w)); invokeRestart("muffleWarning")
  })
  testthat::expect_true(any(grepl(pattern, msgs)),
    info = paste("warnings seen:", paste(msgs, collapse = " | ")))
}

fase1_event <- function(exposure, events, hazard_id = "heat") {
  h <- climaterisk_hazard("heat", "heat", hazard_id = hazard_id, threshold = 35, duration = 1)
  structure(list(events = events, exposure = exposure, hazard = h,
                 provenance = list(input_hash = "fase1")),
            class = c("acr_event", "agriClimateRisk_result"))
}

fase1_exposure <- function(years, stages = "flowering", sites = "A",
                           sowing_dates = as.Date(NA)) {
  g <- expand.grid(year = years, stage_id = stages, .site_id = sites,
                   sowing_date = sowing_dates, stringsAsFactors = FALSE)
  tibble::tibble(
    .site_id = g$.site_id, year = g$year,
    sowing_id = ifelse(is.na(g$sowing_date), NA_character_,
                       paste0(g$.site_id, "_", format(g$sowing_date, "%Y-%m-%d"))),
    sowing_date = g$sowing_date, stage_id = g$stage_id,
    exposure_start = as.Date(paste0(g$year, "-01-01")),
    exposure_end = as.Date(paste0(g$year, "-12-31")),
    expected_steps = 365L, n_steps = 365L, n_valid = 365L,
    complete_dates = TRUE, valid_exposure = TRUE)
}

fase1_events <- function(years, stage_id = "flowering", site = "A",
                         sowing_date = as.Date(NA), hazard_id = "heat",
                         month_day = "01-15") {
  if (!length(years)) return(tibble::tibble(
    event_id = character(), hazard_id = character(), hazard_type = character(),
    .site_id = character(), year = integer(), sowing_id = character(),
    sowing_date = as.Date(character()), stage_id = character(),
    event_start = as.Date(character()), event_end = as.Date(character()),
    duration = integer(), peak = double(), severity = double(),
    threshold = double(), variable = character(), direction = character()))
  d <- as.Date(paste0(years, "-", month_day))
  tibble::tibble(
    event_id = paste0(hazard_id, "_", seq_along(years)), hazard_id = hazard_id,
    hazard_type = "heat", .site_id = site, year = years,
    sowing_id = ifelse(is.na(sowing_date), NA_character_,
                       paste0(site, "_", format(sowing_date, "%Y-%m-%d"))),
    sowing_date = sowing_date, stage_id = stage_id,
    event_start = d, event_end = d, duration = 1L, peak = 40, severity = 1,
    threshold = 35, variable = "tmax", direction = "above")
}

test_that("B1 ensemble pools members: n_draws, sd and dispersion are between-member", {
  h <- climaterisk_hazard("heat", "heat", hazard_id = "heat", threshold = 35, duration = 1)
  mk <- function(p, extra = FALSE) {
    prob <- tibble::tibble(.site_id = "A", sowing_key = "01-01",
                           stage_id = "flowering", hazard_id = "heat",
                           probability = p)
    if (extra) prob <- rbind(prob, tibble::tibble(
      .site_id = "A", sowing_key = "03-01", stage_id = "flowering",
      hazard_id = "heat", probability = 0.5))
    structure(list(probability = prob, definitions = list(hazard = h),
                   provenance = list(input_hash = as.character(p))),
              class = c("acr_risk", "agriClimateRisk_result"))
  }
  u <- suppressWarnings(climaterisk_uncertainty(list(m1 = mk(0), m2 = mk(1)),
                                                method = "ensemble", sources = "members"))
  expect_equal(nrow(u$summary), 1L)
  expect_equal(u$summary$n_draws, 2L)
  expect_equal(u$summary$n_members, 2L)
  expect_equal(u$summary$mean, 0.5)
  expect_equal(u$summary$sd, sqrt(0.5))
  expect_equal(u$summary$mc_se, 0.5)
  expect_true(u$summary$lower < 0.5 && u$summary$upper > 0.5)
  expect_equal(u$summary$status, "small_ensemble_dispersion_only")
  expect_equal(u$diagnostics$interval_method,
               "member_dispersion_quantiles_not_confidence_interval")
  # Non-common strata are counted and warned, not silently dropped.
  expect_warning_matching(
    climaterisk_uncertainty(list(m1 = mk(0), m2 = mk(1, extra = TRUE)),
                            method = "ensemble", sources = "members"),
    "not present in every member")
  # Identical members warn (pseudo-replication).
  expect_warning_matching(
    climaterisk_uncertainty(list(m1 = mk(0.5), m2 = mk(0.5)),
                            method = "ensemble", sources = "members"),
    "identical member")
})

test_that("B2 bootstrap estimand is stage-specific, not P(event in some stage)", {
  years <- 2011:2020
  ex <- fase1_exposure(years, stages = c("vegetative", "flowering"))
  ev <- rbind(fase1_events(years[1:8], "vegetative"),
              fase1_events(years[1:2], "flowering"))
  risk <- climaterisk_probability(fase1_event(ex, ev), min_n = 1)
  expect_equal(risk$probability$probability[risk$probability$stage_id == "flowering"], 0.2)
  u <- suppressWarnings(climaterisk_uncertainty(risk, method = "bootstrap", R = 500, seed = 42))
  expect_true("stage_id" %in% names(u$summary))
  fl <- u$summary[u$summary$stage_id == "flowering", ]
  vg <- u$summary[u$summary$stage_id == "vegetative", ]
  expect_equal(fl$estimate, 0.2); expect_equal(vg$estimate, 0.8)
  expect_true(abs(fl$mean - 0.2) < 0.05)
  expect_true(fl$upper < 0.6)  # 1.0.0 returned mean 1, IC [1,1], no stage
  expect_equal(u$diagnostics$estimand, "stratum_specific_probability_site_sowing_stage_hazard")
})

test_that("B3 k=0 interval is Wilson, never degenerate [0,0]; guardrails fire", {
  years <- 2001:2020
  ex <- fase1_exposure(years)
  ev <- fase1_events(integer())
  risk <- climaterisk_probability(fase1_event(ex, ev), min_n = 1)
  expect_equal(risk$probability$probability, 0)
  expect_equal(risk$probability$lower, 0)
  expect_true(risk$probability$upper > 0.1)
  expect_equal(risk$probability$status, "zero_events")
  expect_warning(climaterisk_uncertainty(risk, method = "bootstrap", R = 500, seed = 1),
                 "zero/all events")
  u <- suppressWarnings(climaterisk_uncertainty(risk, method = "bootstrap", R = 500, seed = 1))
  expect_equal(u$summary$lower, 0)
  expect_true(u$summary$upper > 0.1)
  expect_equal(u$summary$interval_method, "wilson_on_original_counts")
  expect_true(is.finite(u$summary$mc_se))
  expect_error(climaterisk_uncertainty(risk, method = "bootstrap", R = 50), "at least 200")
  expect_error(climaterisk_uncertainty(risk, method = "bootstrap", R = 500, sources = "banana"),
               "must be selected from")
  expect_error(climaterisk_uncertainty(risk, method = "bootstrap", R = 500, seed = 1.9),
               "non-negative integer")
  # Caller RNG stream is preserved.
  set.seed(99); expected <- runif(1)
  set.seed(99)
  invisible(suppressWarnings(climaterisk_uncertainty(risk, method = "bootstrap", R = 200, seed = 7)))
  expect_equal(runif(1), expected)
  # Beta point/interval coherence is explicit.
  rb <- climaterisk_probability(fase1_event(ex, ev), method = "beta", min_n = 1)
  expect_equal(rb$probability$probability, 0)
  expect_equal(rb$probability$estimate, 1/22)
  expect_true(rb$probability$lower < rb$probability$estimate &&
              rb$probability$estimate < rb$probability$upper)
})

test_that("B4 year-cluster bootstrap preserves pairing and site cluster", {
  years <- 2001:2020
  hit <- years[seq(1, 20, by = 2)]  # p = 0.5, identical across sowings/sites
  sowing <- as.Date(c("2001-01-01", "2001-02-01"))
  # Two sowing dates (same MM-DD each year via sowing_date year of exposure):
  ex1 <- fase1_exposure(years, sowing_dates = as.Date(paste0(years, "-01-01")))
  ex2 <- fase1_exposure(years, sowing_dates = as.Date(paste0(years, "-02-01")))
  ev1 <- do.call(rbind, lapply(hit, function(y)
    fase1_events(y, sowing_date = as.Date(paste0(y, "-01-01")))))
  ev2 <- do.call(rbind, lapply(hit, function(y)
    fase1_events(y, sowing_date = as.Date(paste0(y, "-02-01")))))
  risk <- climaterisk_probability(fase1_event(rbind(ex1, ex2), rbind(ev1, ev2)),
                                  group_by = c("hazard_id", "stage_id", ".site_id", "sowing_key"),
                                  min_n = 1)
  u <- climaterisk_uncertainty(risk, method = "bootstrap", R = 500, seed = 3)
  d <- u$draws
  a <- d$value[d$sowing_key == "01-01"]; b <- d$value[d$sowing_key == "02-01"]
  expect_equal(length(a), 500L)
  expect_true(all(a == b))            # difference identically 0 (1.0.0: sd 0.15)
  expect_equal(stats::sd(a - b), 0)
  # Moving-block bootstrap also preserves pairing and validates length.
  ub <- climaterisk_uncertainty(risk, method = "bootstrap", R = 200, seed = 3, block_length = 3)
  db <- ub$draws
  expect_true(all(db$value[db$sowing_key == "01-01"] == db$value[db$sowing_key == "02-01"]))
  expect_error(climaterisk_uncertainty(risk, method = "bootstrap", R = 200, block_length = 21),
               "exceeds the number of distinct years")
  # Five identical sites: regional-mean sd reflects 20 year clusters, not 100 cases.
  sites <- paste0("S", 1:5)
  exs <- fase1_exposure(years, sites = sites)
  evs <- do.call(rbind, lapply(sites, function(s) fase1_events(hit, site = s)))
  risks <- climaterisk_probability(fase1_event(exs, evs), min_n = 1)
  us <- climaterisk_uncertainty(risks, method = "bootstrap", R = 1000, seed = 5)
  regional <- tapply(us$draws$value, us$draws$draw, mean)
  expect_true(stats::sd(regional) > 0.08)  # ~sqrt(.25/20)=0.112; iid would be ~0.05
})

fase1_weather_years <- function(years, annual_max, site = "A", drop_december = integer()) {
  rows <- lapply(seq_along(years), function(i) {
    dates <- seq(as.Date(paste0(years[i], "-01-01")), as.Date(paste0(years[i], "-12-31")), by = "day")
    if (years[i] %in% drop_december) dates <- dates[format(dates, "%m") != "12"]
    tmax <- rep(25, length(dates)); tmax[15] <- annual_max[i]
    data.frame(date = dates, station = site, tmin = 10, tmax = tmax, precip = 0)
  })
  d <- do.call(rbind, rows)
  climaterisk_weather(d, station = "station",
    variables = c(tmin = "tmin", tmax = "tmax", precip = "precip"),
    units = c(tmin = "degC", tmax = "degC", precip = "mm"))
}

test_that("B5 EVA returns per-site return levels with intervals and guardrails", {
  set.seed(2026)
  years <- 1996:2020  # 25 blocks: warning below 30, no pooling
  u <- runif(length(years))
  maxima <- 35 + 2/0.1 * ((-log(u))^(-0.1) - 1)  # GEV(mu=35, sigma=2, xi=0.1)
  w <- fase1_weather_years(years, maxima)
  h <- climaterisk_hazard("heat", "heat", hazard_id = "heat", threshold = 35, duration = 1)
  expect_warning(climaterisk_extremes(w, h, method = "eva"), "annual blocks")
  e <- suppressWarnings(climaterisk_extremes(w, h, method = "eva",
                        eva = list(return_periods = c(10, 20, 50))))
  rl <- e$return_levels
  expect_equal(nrow(rl), 3L)
  expect_true(all(is.finite(rl$return_level)))
  expect_true(all(rl$lower < rl$return_level & rl$return_level < rl$upper))
  expect_true(all(diff(rl$return_level) > 0))
  expect_true(all(rl$n_blocks == 25L))
  expect_true(all(rl$status == "ok"))
  truth20 <- 35 + 2/0.1 * ((-log(1 - 1/20))^(-0.1) - 1)
  expect_true(abs(rl$return_level[rl$return_period_years == 20] - truth20) < 4)
  # Too few blocks, unsupported type, unknown settings, extRemes backend: errors.
  w10 <- fase1_weather_years(2011:2020, maxima[1:10])
  expect_error(climaterisk_extremes(w10, h, method = "eva"), "complete annual blocks")
  expect_error(suppressWarnings(climaterisk_extremes(w, h, method = "eva", eva = list(type = "GP"))),
               "only type='GEV'")
  expect_error(suppressWarnings(climaterisk_extremes(w, h, method = "eva", eva = list(banana = 1))),
               "Unknown")
  # cli wraps the message at the console width (at width 80 it breaks
  # between "native" and "per-site"), so match across any whitespace.
  expect_error(climaterisk_extremes(w, h, method = "eva", backend = "extRemes"),
               "native[[:space:]]+per-site[[:space:]]+GEV")
  # Partial year is excluded from blocks, counted in diagnostics.
  wp <- fase1_weather_years(years, maxima, drop_december = 2020)
  ep <- suppressWarnings(climaterisk_extremes(wp, h, method = "eva",
                         eva = list(return_periods = 20, min_blocks = 20)))
  expect_true(all(ep$return_levels$n_blocks == 24L))
  expect_equal(ep$eva_model$models$A$years_excluded_partial, 2020L)
})

test_that("B6 partial year and NA day never fabricate a non-event denominator", {
  h <- climaterisk_hazard("heat", "heat", hazard_id = "heat", threshold = 35, duration = 1)
  # January-only years: invalid annual exposure by default.
  d <- data.frame(date = seq(as.Date("2020-01-01"), as.Date("2020-01-31"), by = "day"),
                  station = "A", tmin = 10, tmax = 36, precip = 0)
  w <- climaterisk_weather(d, station = "station",
    variables = c(tmin = "tmin", tmax = "tmax", precip = "precip"),
    units = c(tmin = "degC", tmax = "degC", precip = "mm"))
  expect_warning(e <- climaterisk_extremes(w, h), "partial calendar years")
  expect_false(e$exposure$valid_exposure)
  expect_equal(e$exposure$exposure_status, "partial_calendar_year")
  expect_error(suppressWarnings(climaterisk_probability(e, min_n = 1)), "No valid complete exposures")
  # NA on the event day in 5 of 10 full years, break_run: those exposures are
  # invalid (not non-events); bounds span the truth p=1.
  years <- 2011:2020
  rows <- lapply(years, function(y) {
    dates <- seq(as.Date(paste0(y, "-01-01")), as.Date(paste0(y, "-12-31")), by = "day")
    tmax <- rep(25, length(dates)); tmax[15] <- 38
    if (y <= 2015) tmax[15] <- NA
    data.frame(date = dates, station = "A", tmin = 10, tmax = tmax, precip = 0)
  })
  w2 <- climaterisk_weather(do.call(rbind, rows), station = "station",
    variables = c(tmin = "tmin", tmax = "tmax", precip = "precip"),
    units = c(tmin = "degC", tmax = "degC", precip = "mm"))
  expect_warning(e2 <- climaterisk_extremes(w2, h, na_policy = "break_run"), "missing hazard-variable")
  expect_equal(sum(e2$exposure$valid_exposure), 5L)
  expect_true(all(e2$exposure$n_valid[e2$exposure$year <= 2015] ==
                  e2$exposure$expected_steps[e2$exposure$year <= 2015] - 1L))
  r <- climaterisk_probability(e2, min_n = 1)
  expect_equal(r$probability$n, 5L)
  expect_equal(r$probability$probability, 1)
  expect_equal(r$probability$n_invalid, 5L)
  expect_equal(r$probability$probability_min, 0.5)
  expect_equal(r$probability$probability_max, 1)
  # Pooling stages in group_by warns about the changed estimand unit.
  ex <- fase1_exposure(2011:2020, stages = c("vegetative", "flowering"))
  ev <- fase1_events(2011:2012, "flowering")
  expect_warning(climaterisk_probability(fase1_event(ex, ev),
                   group_by = c("hazard_id", ".site_id"), min_n = 1), "pools distinct")
})

test_that("B7 decompose is centred under the null and declares confounding", {
  set.seed(11)
  gcm <- rep(paste0("G", 1:10), each = 2)
  future <- tibble::tibble(
    .site_id = "A", sowing_key = "01-01", stage_id = "flowering",
    hazard_id = "heat", metric = "risk_heat",
    label = paste0("M", 1:20), gcm = gcm, member = rep(c("r1", "r2"), 10),
    ssp = "SSP2-4.5", value = rnorm(20))  # pure noise: no GCM effect
  sc <- structure(list(future = future, scenario_metadata = data.frame(label = future$label),
                       provenance = list(input_hash = "fase1")),
                  class = c("acr_scenario", "agriClimateRisk_result"))
  u <- climaterisk_uncertainty(sc, method = "decompose")  # default sources now valid
  g <- u$summary[u$summary$source == "gcm", ]
  expect_equal(g$null_expected_between_fraction, 9/19)
  expect_true(abs(g$between_fraction_corrected) < abs(g$between_fraction - 9/19) + 0.35)
  expect_true(is.finite(g$between_fraction_jackknife_se))
  expect_null(u$sensitivity)
  ssp <- u$summary[u$summary$source == "ssp", ]
  expect_true(is.na(ssp$between_fraction_corrected))
  expect_equal(ssp$status, "not_estimable_single_group_or_no_within_df")
  mem <- u$summary[u$summary$source == "member", ]
  expect_true(grepl("member_nested_within_gcm", mem$status))
  expect_true(grepl("not_estimable_no_within_df", mem$status))
  expect_true(is.na(mem$between_fraction_corrected))
  expect_equal(mem$n_groups, 20L)
  # Perfect GCM/SSP confounding is flagged, not read as two decompositions.
  future2 <- future; future2$ssp <- future2$gcm
  sc2 <- sc; sc2$future <- future2
  u2 <- climaterisk_uncertainty(sc2, method = "decompose", sources = c("gcm", "ssp"))
  expect_true(all(grepl("confounded_with", u2$summary$status)))
})

test_that("post-verification: decompose jackknife SE matches empirical sd under the null", {
  # 1.0.0.9001 SE had median 2.28 here (empirical sd 0.31): spurious (n-1)
  # factor + delete-one-member instead of delete-one-group.  Regression:
  # median/mean reported SE must be on the empirical-sd scale.
  set.seed(20261223)
  gcm <- rep(paste0("G", 1:10), each = 2)
  mk <- function(value) {
    future <- tibble::tibble(
      .site_id = "A", sowing_key = "01-01", stage_id = "flowering",
      hazard_id = "heat", metric = "risk_heat",
      label = paste0("M", 1:20), gcm = gcm, member = rep(c("r1", "r2"), 10),
      ssp = "SSP2-4.5", value = value)
    structure(list(future = future,
                   scenario_metadata = data.frame(label = future$label),
                   provenance = list(input_hash = "fase1")),
              class = c("acr_scenario", "agriClimateRisk_result"))
  }
  reps <- 300L
  frac <- se <- numeric(reps)
  for (i in seq_len(reps)) {
    value <- rnorm(20)  # pre-drawn: caller stream, not the package seed
    u <- climaterisk_uncertainty(mk(value), method = "decompose",
                                 sources = "gcm")
    frac[i] <- u$summary$between_fraction_corrected
    se[i] <- u$summary$between_fraction_jackknife_se
  }
  expect_true(all(is.finite(se)))
  expect_lt(abs(mean(frac)), 0.05)
  expect_gt(median(se) / sd(frac), 0.6)
  expect_lt(median(se) / sd(frac), 1.5)
  expect_gt(mean(se) / sd(frac), 0.6)
  expect_lt(mean(se) / sd(frac), 1.5)
  expect_lt(median(se), 1)  # the 9001 SE had median 2.28 in this design
})

test_that("post-verification: GCM/SSP nesting flagged, crossed design not, zero variance status", {
  set.seed(7)
  mk <- function(gcm, ssp, member, value) {
    future <- tibble::tibble(
      .site_id = "A", sowing_key = "01-01", stage_id = "flowering",
      hazard_id = "heat", metric = "risk_heat",
      label = paste0("M", seq_along(value)), gcm = gcm, member = member,
      ssp = ssp, value = value)
    structure(list(future = future,
                   scenario_metadata = data.frame(label = future$label),
                   provenance = list(input_hash = "fase1")),
              class = c("acr_scenario", "agriClimateRisk_result"))
  }
  # Nested: G1-G5 only ssp245, G6-G10 only ssp585 (2 members each).
  gcm <- rep(paste0("G", 1:10), each = 2)
  ssp <- rep(ifelse(1:10 <= 5, "ssp245", "ssp585"), each = 2)
  u <- climaterisk_uncertainty(
    mk(gcm, ssp, rep(c("r1", "r2"), 10), rnorm(20)),
    method = "decompose", sources = c("gcm", "ssp"))
  expect_true(all(grepl("ssp_nested_within_gcm_not_separable", u$summary$status)))
  expect_true("ssp_nested_within_gcm_not_separable" %in% u$diagnostics$design_flags)
  g <- u$summary[u$summary$source == "gcm", ]
  s <- u$summary[u$summary$source == "ssp", ]
  expect_true(is.finite(g$between_fraction_jackknife_se))
  # A 2-group source has no delete-one-group jackknife: NA, reason declared.
  expect_true(is.na(s$between_fraction_jackknife_se))
  expect_true(grepl("jackknife_se_unavailable_fewer_than_3_groups", s$status))
  # Crossed: every GCM under both SSPs -- no nesting/confounding flag.
  gcm2 <- rep(paste0("G", 1:5), each = 4)
  ssp2 <- rep(rep(c("ssp245", "ssp585"), each = 2), 5)
  u2 <- climaterisk_uncertainty(
    mk(gcm2, ssp2, rep(c("r1", "r2"), 10), rnorm(20)),
    method = "decompose", sources = c("gcm", "ssp"))
  expect_false(any(grepl("nested_within_gcm_not_separable|confounded_with",
                         u2$summary$status)))
  expect_equal(u2$summary$status[u2$summary$source == "gcm"], "ok")
  # Crossed SSP groups share GCMs: SSP jackknife SE unavailable, declared.
  s2 <- u2$summary[u2$summary$source == "ssp", ]
  expect_true(is.na(s2$between_fraction_jackknife_se))
  expect_true(grepl("jackknife_se_unavailable", s2$status))
  # Zero total variance: NA fractions with their own status, not "ok".
  u3 <- climaterisk_uncertainty(
    mk(gcm, rep("ssp245", 20), rep(c("r1", "r2"), 10), rep(0.3, 20)),
    method = "decompose", sources = "gcm")
  expect_true(is.na(u3$summary$between_fraction_corrected))
  expect_true(is.na(u3$summary$between_fraction_jackknife_se))
  expect_true(grepl("zero_variance", u3$summary$status))
})

test_that("B8 compound reports independence expectation and dependence intervals", {
  years <- 1901:2100  # 200 cases: A 100, B 100, both/concurrent 80
  ex <- fase1_exposure(years)
  a <- fase1_event(ex, fase1_events(years[1:100], hazard_id = "a"), "a")
  b <- fase1_event(ex, fase1_events(c(years[1:80], years[101:120]), hazard_id = "b"), "b")
  out <- climaterisk_compound(list(a, b), relation = "concurrent")
  j <- out$joint_summary
  expect_equal(nrow(j), 1L)
  expect_equal(j$probability, 0.4)
  expect_equal(j$expected_both_under_independence, 0.25)
  expect_equal(j$both_occurred_probability, 0.4)
  expect_equal(j$conditional_probability, 0.8)
  expect_true(j$conditional_lower < 0.8 && j$conditional_upper > 0.8)
  dep <- out$dependence
  expect_equal(dep$phi_with_other[1], 0.6)
  expect_true(dep$phi_lower[1] < 0.6 && dep$phi_upper[1] > 0.6)
  expect_equal(dep$odds_ratio[1], 16)
  expect_true(dep$odds_ratio_lower[1] < 16 && dep$odds_ratio_upper[1] > 16)
  expect_equal(dep$phi_definition[1], "case_level_cooccurrence_not_temporal_overlap")
  # Same-case co-occurrence without temporal overlap: phi=1, joint=0, both shown.
  years2 <- 2011:2020
  ex2 <- fase1_exposure(years2)
  a2 <- fase1_event(ex2, fase1_events(years2[1:5], hazard_id = "a", month_day = "01-15"), "a")
  b2 <- fase1_event(ex2, fase1_events(years2[1:5], hazard_id = "b", month_day = "12-15"), "b")
  out2 <- climaterisk_compound(list(a2, b2), relation = "concurrent")
  expect_equal(out2$joint_summary$probability, 0)
  expect_equal(out2$joint_summary$both_occurred_probability, 0.5)
  expect_equal(out2$dependence$phi_with_other[1], 1)
  # Boundary phi: no silent degenerate [1,1] Fisher interval; NA + flag.
  expect_true(is.na(out2$dependence$phi_lower[1]))
  expect_true(is.na(out2$dependence$phi_upper[1]))
  expect_true(grepl("phi_boundary_interval_unavailable",
                    out2$dependence$dependence_status[1]))
  # Disjoint stages have no common case.
  exa <- fase1_exposure(years2, stages = "flowering")
  exb <- fase1_exposure(years2, stages = "vegetative")
  aa <- fase1_event(exa, fase1_events(years2[1:5], "flowering", hazard_id = "a"), "a")
  bb <- fase1_event(exb, fase1_events(years2[1:5], "vegetative", hazard_id = "b"), "b")
  expect_error(climaterisk_compound(list(aa, bb)), "No common valid exposures")
  # Matching combination cap fires before enumeration.
  many <- fase1_events(rep(2020L, 1500), hazard_id = "a")
  many$event_id <- paste0("a_", seq_len(1500))
  manyb <- many; manyb$hazard_id <- "b"; manyb$event_id <- paste0("b_", seq_len(1500))
  ex1 <- fase1_exposure(2020)
  expect_error(climaterisk_compound(list(fase1_event(ex1, many, "a"),
                                         fase1_event(ex1, manyb, "b"))),
               "combinations")
})

test_that("MC validation is scalar/finite and MC-SE is reported", {
  obj <- climaterisk_completion(fixture_decision_weather(2020:2022, FALSE),
                                fixture_early_crop(), c("01-01", "02-01"), deadline = 60)
  rec <- function(parameters, object) c(m = parameters[["x"]])
  expect_error(climaterisk_uncertainty(obj, method = "monte_carlo", R = 200,
    distributions = list(x = list(dist = "beta", shape1 = c(1, 2), shape2 = 1)),
    recompute = rec), "one finite numeric")
  expect_error(climaterisk_uncertainty(obj, method = "monte_carlo", R = 200,
    distributions = list(x = list(dist = "uniform", min = c(0, 5), max = 1)),
    recompute = rec), "one finite numeric")
  u <- climaterisk_uncertainty(obj, method = "monte_carlo", R = 500, seed = 2,
    distributions = list(x = list(dist = "uniform", min = 0, max = 1)), recompute = rec)
  expect_true(is.finite(u$summary$mc_se) && u$summary$mc_se > 0)
  expect_equal(u$summary$mc_se, u$summary$sd / sqrt(500))
})

test_that("forecast and scenario-agreement probabilities carry finite-ensemble MC-SE", {
  fc <- data.frame(case_id = rep(1:10, each = 4), member = rep(1:4, 10),
                   occurred = rep(c(1, 1, 0, 0), 10))
  ob <- data.frame(case_id = 1:10, observed = rep(c(1, 0), 5))
  f <- suppressWarnings(climaterisk_forecast(fc, ob))
  expect_true(all(abs(f$probabilities$mc_se - sqrt(0.25/4)) < 1e-12))
  change <- tibble::tibble(.site_id = "A", sowing_key = "01-01",
    stage_id = "flowering", hazard_id = "heat", metric = "risk_heat",
    label = c("M1", "M2", "M3"), delta = c(0.1, 0.2, -0.05),
    future_value = c(0.3, 0.4, 0.15))
  ag <- agriClimateRisk:::.acr_scenario_agreement(change)
  expect_true(is.finite(ag$mc_se_mean_future))
  expect_true(is.finite(ag$mc_se_direction_agreement))
  expect_equal(ag$status, "small_ensemble_dispersion_only")
})
