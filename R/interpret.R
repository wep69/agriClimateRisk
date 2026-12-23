# Interpretation layer (Fase 2): presentation tables with declared reading
# rules. This file never recomputes a scientific result: it re-presents
# estimates, intervals, denominators and statuses already stored in result
# objects, and adds a rule-based, non-causal reading against a declared
# threshold (or, for scenario deltas, against zero change).

.acr_stratum_label <- function(z, cols) {
  cols <- intersect(cols, names(z))
  cols <- cols[vapply(cols, function(nm) any(!is.na(z[[nm]])), logical(1))]
  if (!length(cols)) return(rep("all", nrow(z)))
  parts <- lapply(cols, function(nm) {
    v <- as.character(z[[nm]]); v[is.na(v)] <- "NA"
    paste0(nm, "=", v)
  })
  do.call(paste, c(parts, sep = "; "))
}

# Declared reading rule. `kind` distinguishes a confidence/credible interval
# from between-member dispersion and from sensitivity bounds, so the reading
# never upgrades dispersion into inference.
.acr_reading <- function(estimate, lower, upper, reference, kind, language = "en") {
  pt <- identical(language, "pt-BR")
  n <- length(estimate)
  code <- character(n); text <- character(n)
  for (i in seq_len(n)) {
    est <- estimate[i]; lo <- lower[i]; hi <- upper[i]; ref <- reference[i]
    if (!is.finite(est)) {
      code[i] <- "not_estimable_na"
      text[i] <- if (pt) "Nao estimavel (NA explicito; nao e zero nem baixo risco)."
        else "Not estimable (explicit NA; not zero and not low risk)."
      next
    }
    if (!is.finite(ref)) {
      code[i] <- "no_declared_reference"
      text[i] <- if (pt) "Sem limiar declarado: apenas a estimativa e o intervalo sao lidos; nenhuma regra de decisao e aplicada."
        else "No declared threshold: only the estimate and interval are read; no decision rule is applied."
      next
    }
    has_int <- is.finite(lo) && is.finite(hi)
    noun <- switch(kind[min(i, length(kind))],
      confidence_interval = if (pt) "intervalo" else "interval",
      dispersion_quantiles = if (pt) "dispersao entre membros (nao e intervalo de confianca)" else "between-member dispersion (not a confidence interval)",
      sensitivity_dispersion = if (pt) "dispersao de sensibilidade (nao e intervalo de confianca)" else "sensitivity dispersion (not a confidence interval)",
      sensitivity_bounds = if (pt) "limites de sensibilidade" else "sensitivity bounds",
      posterior_hdi = if (pt) "intervalo de credibilidade posterior (HDI; nao e intervalo de confianca)" else "posterior HDI (credible interval; not a confidence interval)",
      if (pt) "intervalo" else "interval")
    if (has_int && hi < ref) {
      code[i] <- "interval_entirely_below_reference"
      text[i] <- if (pt) sprintf("Estimativa e %s inteiramente abaixo do valor de referencia declarado.", noun)
        else sprintf("Estimate and %s entirely below the declared reference value.", noun)
    } else if (has_int && lo > ref) {
      code[i] <- "interval_entirely_above_reference"
      text[i] <- if (pt) sprintf("Estimativa e %s inteiramente acima do valor de referencia declarado.", noun)
        else sprintf("Estimate and %s entirely above the declared reference value.", noun)
    } else if (has_int) {
      code[i] <- "interval_crosses_reference"
      text[i] <- if (pt) sprintf("O %s cruza o valor de referencia declarado: a leitura contra o limiar nao e robusta a incerteza reportada.", noun)
        else sprintf("The %s crosses the declared reference value: the reading against the threshold is not robust to the reported uncertainty.", noun)
    } else if (est < ref) {
      code[i] <- "estimate_below_reference_no_interval"
      text[i] <- if (pt) "Estimativa pontual abaixo do valor de referencia, sem intervalo reportado: nao ler como certeza."
        else "Point estimate below the reference value, with no interval reported: do not read as certainty."
    } else if (est > ref) {
      code[i] <- "estimate_above_reference_no_interval"
      text[i] <- if (pt) "Estimativa pontual acima do valor de referencia, sem intervalo reportado: nao ler como certeza."
        else "Point estimate above the reference value, with no interval reported: do not read as certainty."
    } else {
      code[i] <- "estimate_at_reference_no_interval"
      text[i] <- if (pt) "Estimativa pontual igual ao valor de referencia, sem intervalo reportado."
        else "Point estimate equal to the reference value, with no interval reported."
    }
  }
  list(code = code, text = text)
}

.acr_interp_row <- function(stratum, quantity, unit, estimate, lower, upper,
                            interval_type, interval_method, conf, reference,
                            reference_label, se, mc_se, n, n_detail, status,
                            language, reading_code = NULL,
                            reading_text = NULL) {
  rd <- .acr_reading(estimate, lower, upper, reference, interval_type, language)
  # Caller-supplied reading (e.g. the three-way Bayes-vs-ROPE reading, which
  # must never be upgraded to "entirely above/below" the point threshold).
  if (!is.null(reading_code)) rd$code <- reading_code
  if (!is.null(reading_text)) rd$text <- reading_text
  guard <- if (identical(language, "pt-BR"))
    " Leitura descritiva sob as definicoes e casos declarados; nao e efeito causal nem recomendacao."
  else
    " Descriptive reading under the declared definitions and cases; not a causal effect and not a recommendation."
  tibble::tibble(
    stratum = stratum, quantity = quantity, unit = unit,
    estimate = estimate, lower = lower, upper = upper,
    interval_type = interval_type, interval_method = interval_method,
    conf = conf, reference = reference, reference_label = reference_label,
    difference_from_reference = estimate - reference,
    difference_pp = ifelse(unit == "probability", 100 * (estimate - reference), NA_real_),
    se = se, mc_se = mc_se, n = n, n_detail = n_detail, status = status,
    reading_rule = rd$code, reading = paste0(rd$text, guard))
}

.acr_col_or_na <- function(z, nm, n = nrow(z)) {
  if (nm %in% names(z)) z[[nm]] else rep(NA_real_, n)
}
.acr_chr_or <- function(z, nm, default, n = nrow(z)) {
  if (nm %in% names(z)) as.character(z[[nm]]) else rep(default, n)
}

#' Build an interpretation table for a result object
#'
#' Re-presents a computed result as an interpretation table: estimate,
#' interval (labelled as confidence/credible interval, between-member
#' dispersion, sensitivity dispersion/bounds, or none), declared threshold
#' or delta reference, difference (percentage points for probabilities),
#' Monte Carlo standard error where the quantity was simulated (`NA` with
#' the analytic `se` otherwise), denominator `n`, status, and a rule-based
#' non-causal reading. Nothing is recomputed and no recommendation is made
#' without a user-declared `threshold` (scenario deltas are read against
#' zero change; sowing candidates against their stored constraints).
#' Missing estimates stay explicit `NA` rows (`reading_rule =
#' "not_estimable_na"`), never zeros.
#'
#' @param x An `acr_risk`, `acr_completion`, `acr_sowing`, `acr_compound`,
#'   `acr_event` (return levels), `acr_scenario`, `acr_uncertainty`,
#'   `acr_forecast`, or `acr_bayes` object (posterior HDI rows labelled
#'   `interval_type = "posterior_hdi"`, never merged with frequentist
#'   confidence intervals; the reading is the object's three-way
#'   Bayes-vs-ROPE reading -- `above_rope` / `below_rope` /
#'   `inconclusive_vs_rope` -- against the ROPE around the reference
#'   threshold, never "entirely above/below" the point threshold when that
#'   reading is inconclusive).
#' @param threshold Optional single finite declared decision threshold on
#'   the estimate scale (probability in `[0, 1]` for probability quantities;
#'   outside `[0, 1]` errors for probability quantities, including
#'   bootstrap/ensemble/Monte Carlo estimates on a probability scale).
#'   `NULL` applies no decision rule, except stored sowing constraints, the
#'   zero-change reference for scenario deltas, and the calibration
#'   reference for forecast reliability bins. A supplied `threshold` is
#'   always used as the reference (for forecast bins it replaces the
#'   calibration reference, which is then reported in `n_detail`); it is
#'   never silently ignored. For `acr_bayes`, `NULL` uses the stored
#'   threshold and its ROPE; a supplied `threshold` recentres the ROPE
#'   (same stored `rope_delta`) on it for the three-way reading, while
#'   `P(p > threshold)` / `P(ROPE)` / `pd` in `n_detail` remain the stored
#'   quantities and are labelled as such.
#' @param language `en` or `pt-BR` for the reading text.
#' @param ... Reserved; must be empty.
#' @return A tibble with one row per stratum/quantity and columns
#'   `stratum`, `quantity`, `unit`, `estimate`, `lower`, `upper`,
#'   `interval_type`, `interval_method`, `conf`, `reference`,
#'   `reference_label`, `difference_from_reference`, `difference_pp`, `se`,
#'   `mc_se`, `n`, `n_detail`, `status`, `reading_rule`, `reading`.
#' @export
#' @seealso [climaterisk_probability()], [plot.acr()], [climaterisk_report()]
#'   Extended executable examples are installed in
#'   `inst/examples/climaterisk_table.R`.
#' @references
#'
#'   Wilson, E. B. (1927). Probable inference, the law of
#'   succession, and statistical inference. Journal of the American
#'   Statistical Association, 22(158), 209-212.
#'
#'   Okabe, M. and Ito, K. (2008). Color universal design (CUD):
#'   how to make figures and presentations that are friendly to
#'   colorblind people. (Palette used redundantly with symbol/line type.)
#' @examples
#'
#' w0 <- read.csv(system.file("extdata", "acr_demo_semiarid.csv",
#'                            package = "agriClimateRisk"))
#' w <- climaterisk_weather(
#'   w0, station = "station",
#'   variables = c(tmin = "tmin", tmax = "tmax", precip = "precip"),
#'   units = c(tmin = "degC", tmax = "degC", precip = "mm"))
#' ev <- climaterisk_extremes(
#'   w, climaterisk_hazard("heat", "heat", threshold = 36,
#'                         duration = 3))
#' r <- climaterisk_probability(ev, method = "wilson", min_n = 1)
#' climaterisk_table(r, threshold = 0.30)
climaterisk_table <- function(x, threshold = NULL, language = c("en", "pt-BR"), ...) {
  if (length(list(...))) .acr_abort("Unknown arguments in ...: {paste(names(list(...)),collapse=', ')}.")
  language <- .acr_match_arg(language, c("en", "pt-BR"), "language")
  if (!is.null(threshold) &&
      (!is.numeric(threshold) || length(threshold) != 1L || !is.finite(threshold)))
    .acr_abort("{.arg threshold} must be NULL or one finite number (a declared decision threshold).")
  ref <- if (is.null(threshold)) NA_real_ else as.numeric(threshold)
  ref_label <- if (is.null(threshold)) "none_declared" else "user_declared_threshold"
  check_prob_ref <- function() {
    if (is.finite(ref) && (ref < 0 || ref > 1))
      .acr_abort("{.arg threshold} for a probability quantity must lie in [0, 1] (got {ref}).")
  }

  if (inherits(x, "acr_risk")) {
    check_prob_ref(); z <- x$probability
    return(.acr_interp_row(
      .acr_stratum_label(z, c("hazard_id", "stage_id", "sowing_key", ".site_id")),
      "event_probability", "probability", z$probability, z$lower, z$upper,
      ifelse(is.finite(z$lower), "confidence_interval", "none"),
      .acr_chr_or(z, "interval_method", "unknown"), .acr_col_or_na(z, "conf"),
      rep(ref, nrow(z)), rep(ref_label, nrow(z)),
      .acr_col_or_na(z, "se"), .acr_col_or_na(z, "mc_se"), z$n,
      paste0("events=", z$events, "; n_invalid=", .acr_col_or_na(z, "n_invalid"),
             "; sensitivity_bounds=[", format(.acr_col_or_na(z, "probability_min"), digits = 3),
             ",", format(.acr_col_or_na(z, "probability_max"), digits = 3), "]"),
      .acr_chr_or(z, "status", "unknown"), language))
  }
  if (inherits(x, "acr_completion")) {
    check_prob_ref(); z <- x$summary
    return(.acr_interp_row(
      .acr_stratum_label(z, c(".site_id", "sowing_key", "cultivar")),
      "completion_probability", "probability", z$probability, z$lower, z$upper,
      ifelse(is.finite(z$lower), "confidence_interval", "none"),
      .acr_chr_or(z, "interval_method", "unknown"), .acr_col_or_na(z, "conf"),
      rep(ref, nrow(z)), rep(ref_label, nrow(z)),
      .acr_col_or_na(z, "se"), .acr_col_or_na(z, "mc_se"), z$n,
      paste0("completed=", z$completed), .acr_chr_or(z, "status", "unknown"), language))
  }
  if (inherits(x, "acr_sowing")) {
    check_prob_ref(); z <- x$candidates
    cons <- x$constraints
    ref_for <- function(metric) {
      if (is.finite(ref)) return(list(v = ref, lab = ref_label))
      if (is.data.frame(cons) && nrow(cons) && metric %in% cons$metric) {
        i <- match(metric, cons$metric)
        return(list(v = as.numeric(cons$value[i]),
                    lab = paste0("stored_constraint:", metric, " ", cons$operator[i], " ", cons$value[i])))
      }
      list(v = NA_real_, lab = "none_declared")
    }
    rows <- list()
    r <- ref_for("completion_probability")
    rows[[1]] <- .acr_interp_row(
      .acr_stratum_label(z, c(".site_id", "sowing_key")), "completion_probability",
      "probability", z$completion_probability, z$completion_lower, z$completion_upper,
      ifelse(is.finite(z$completion_lower), "confidence_interval", "none"),
      rep("wilson_or_declared_completion_interval", nrow(z)), rep(NA_real_, nrow(z)),
      rep(r$v, nrow(z)), rep(r$lab, nrow(z)),
      .acr_col_or_na(z, "completion_se"), .acr_col_or_na(z, "completion_mc_se"),
      .acr_col_or_na(z, "n"),
      paste0("is_feasible=", z$is_feasible, "; pareto=", z$pareto,
             " (feasibility/Pareto use point estimates; see reading vs interval)"),
      .acr_chr_or(z, "completion_status", "unknown"), language)
    risk_cols <- grep("^risk_[^_]+$", names(z), value = TRUE)
    risk_cols <- setdiff(risk_cols, grep("_(se|mc_se|lower|upper|status)$", risk_cols, value = TRUE))
    for (m in risk_cols) {
      r <- ref_for(m)
      lo <- .acr_col_or_na(z, paste0(m, "_lower")); hi <- .acr_col_or_na(z, paste0(m, "_upper"))
      n_risk <- if ("risk_matrix" %in% names(x) && nrow(x$risk_matrix)) {
        rm_ <- x$risk_matrix[x$risk_matrix$hazard_id == sub("^risk_", "", m), , drop = FALSE]
        rm_$n[match(paste(z$.site_id, z$sowing_key), paste(rm_$.site_id, rm_$sowing_key))]
      } else rep(NA_real_, nrow(z))
      rows[[length(rows) + 1L]] <- .acr_interp_row(
        .acr_stratum_label(z, c(".site_id", "sowing_key")), m, "probability",
        z[[m]], lo, hi, ifelse(is.finite(lo), "confidence_interval", "none"),
        rep("wilson", nrow(z)), rep(0.95, nrow(z)), rep(r$v, nrow(z)), rep(r$lab, nrow(z)),
        .acr_col_or_na(z, paste0(m, "_se")), .acr_col_or_na(z, paste0(m, "_mc_se")),
        as.numeric(n_risk),
        paste0("is_feasible=", z$is_feasible, "; pareto=", z$pareto),
        .acr_chr_or(z, paste0(m, "_status"), "unknown"), language)
    }
    return(tibble::as_tibble(do.call(rbind, rows)))
  }
  if (inherits(x, "acr_compound")) {
    check_prob_ref(); z <- x$joint_summary
    strat <- .acr_stratum_label(z, c(".site_id", "sowing_key", "stage_id"))
    rows <- list(
      .acr_interp_row(strat, "compound_joint_probability", "probability",
        z$probability, z$lower, z$upper,
        ifelse(is.finite(z$lower), "confidence_interval", "none"), "wilson",
        .acr_col_or_na(z, "conf"), rep(ref, nrow(z)), rep(ref_label, nrow(z)),
        .acr_col_or_na(z, "se"), .acr_col_or_na(z, "mc_se"), z$n,
        paste0("compound_events=", z$compound_events,
               "; expected_both_under_independence=", format(z$expected_both_under_independence, digits = 3),
               "; both_occurred=", format(z$both_occurred_probability, digits = 3),
               "; excess_over_independence_pp=", format(100 * z$excess_both_over_independence, digits = 3)),
        .acr_chr_or(z, "status", "unknown"), language),
      .acr_interp_row(strat, "compound_conditional_probability", "probability",
        z$conditional_probability, z$conditional_lower, z$conditional_upper,
        ifelse(is.finite(z$conditional_lower), "confidence_interval", "none"), "wilson",
        .acr_col_or_na(z, "conf"), rep(ref, nrow(z)), rep(ref_label, nrow(z)),
        rep(NA_real_, nrow(z)), rep(NA_real_, nrow(z)), z$conditional_n,
        paste0("denominator=first_hazard_cases; ", z$conditional_definition),
        ifelse(is.finite(z$conditional_probability), "ok", "no_first_hazard_cases"), language))
    return(tibble::as_tibble(do.call(rbind, rows)))
  }
  if (inherits(x, "acr_event")) {
    z <- x$return_levels
    if (is.null(z) || !nrow(z))
      .acr_abort("climaterisk_table() for acr_event needs EVA return levels (method='eva'); this object has none. Event counts are in summary(x); no return level is fabricated.")
    unit <- x$hazard@parameters$unit
    if (is.null(unit) || !nzchar(unit)) unit <- z$variable[1]
    return(.acr_interp_row(
      .acr_stratum_label(z, c(".site_id", "variable", "direction", "return_period_years")),
      "return_level", unit, z$return_level, z$lower, z$upper,
      ifelse(is.finite(z$lower), "confidence_interval", "none"),
      z$interval_method, z$conf, rep(ref, nrow(z)), rep(ref_label, nrow(z)),
      .acr_col_or_na(z, "se"), rep(NA_real_, nrow(z)), z$n_blocks,
      paste0("annual_blocks; exceedance_probability=", format(z$exceedance_probability, digits = 3),
             "; profile interval coverage measured ~0.90-0.91 at nominal 95% (Fase 1)"),
      z$status, language))
  }
  if (inherits(x, "acr_scenario")) {
    z <- x$ensemble_agreement
    if (!nrow(z)) .acr_abort("Scenario object has no ensemble agreement rows to tabulate.")
    base <- x$baseline
    bkey <- .acr_group_key(base, c(".site_id", "sowing_key", "stage_id", "hazard_id", "metric"))
    zkey <- .acr_group_key(z, c(".site_id", "sowing_key", "stage_id", "hazard_id", "metric"))
    baseline_value <- base$value[match(zkey, bkey)]
    dref <- if (is.finite(ref)) ref else 0
    dlab <- if (is.finite(ref)) ref_label else "zero_change_reference"
    return(.acr_interp_row(
      .acr_stratum_label(z, c(".site_id", "sowing_key", "stage_id", "hazard_id", "metric")),
      "scenario_delta_future_minus_baseline", "probability", z$mean_delta,
      z$lower - baseline_value, z$upper - baseline_value,
      "dispersion_quantiles",
      "member_dispersion_quantiles_not_confidence_interval (future quantiles shifted by baseline)",
      rep(NA_real_, nrow(z)), rep(dref, nrow(z)), rep(dlab, nrow(z)),
      .acr_col_or_na(z, "sd_future"), .acr_col_or_na(z, "mc_se_mean_future"),
      z$n_members,
      paste0("members; estimate=mean_delta; median_delta=",
             format(z$median - baseline_value, digits = 3),
             " (dispersion interval is centred on the median, not the mean)",
             "; baseline=", format(baseline_value, digits = 3),
             "; future_median=", format(z$median, digits = 3),
             "; direction=", z$direction,
             "; direction_agreement=", format(z$direction_agreement, digits = 3),
             " (mc_se=", format(.acr_col_or_na(z, "mc_se_direction_agreement"), digits = 3), ")"),
      .acr_chr_or(z, "status", "unknown"), language))
  }
  if (inherits(x, "acr_uncertainty")) {
    z <- x$summary
    if (identical(x$method, "decompose")) {
      se <- .acr_col_or_na(z, "between_fraction_jackknife_se")
      est <- .acr_col_or_na(z, "between_fraction_corrected")
      return(.acr_interp_row(
        .acr_stratum_label(z, c(".site_id", "sowing_key", "stage_id", "hazard_id",
                                "metric", "source", "stratum")),
        "between_fraction_corrected", "fraction", est,
        est - 1.96 * se, est + 1.96 * se,
        ifelse(is.finite(se), "sensitivity_dispersion", "none"),
        "delete_one_group_jackknife_se_scale_not_wald_calibration",
        rep(NA_real_, nrow(z)), rep(if (is.finite(ref)) ref else 0, nrow(z)),
        rep(if (is.finite(ref)) ref_label else "zero_between_fraction_null_reference", nrow(z)),
        se, rep(NA_real_, nrow(z)),
        .acr_col_or_na(z, "n_groups"),
        "groups; fractions not additive across sources; Wald coverage below nominal at small g (declared)",
        .acr_chr_or(z, "status", "unknown"), language))
    }
    kind <- switch(x$method,
      bootstrap = "confidence_interval",
      ensemble = "dispersion_quantiles",
      monte_carlo = "sensitivity_dispersion", "none")
    est <- if ("estimate" %in% names(z)) z$estimate else z$mean
    # Probability scale (bootstrap always; ensemble/Monte Carlo when the
    # stored values lie in [0, 1]): a threshold outside [0, 1] errors
    # instead of being read against an impossible reference.
    uvals <- c(est, z$lower, z$upper); uvals <- uvals[is.finite(uvals)]
    prob_scale <- identical(x$method, "bootstrap") ||
      (length(uvals) > 0L && all(uvals >= -0.001 & uvals <= 1.001))
    if (prob_scale) check_prob_ref()
    n <- if ("n_cases" %in% names(z)) z$n_cases
         else if ("n_members" %in% names(z)) z$n_members else z$n_draws
    detail <- switch(x$method,
      bootstrap = paste0("cases; events=", .acr_col_or_na(z, "events"),
                         "; draws_R=", z$n_draws, "; percentile diagnostic=[",
                         format(.acr_col_or_na(z, "percentile_lower"), digits = 3), ",",
                         format(.acr_col_or_na(z, "percentile_upper"), digits = 3), "]"),
      ensemble = paste0("members; sd_between_members=", format(z$sd, digits = 3)),
      monte_carlo = paste0("parameter draws R=", z$n_draws,
                           "; independent parameter draws (declared)"),
      "")
    return(.acr_interp_row(
      .acr_stratum_label(z, c(".site_id", "sowing_key", "stage_id", "hazard_id", "metric")),
      paste0(x$method, "_estimate"), if (prob_scale) "probability" else "metric",
      est, z$lower, z$upper,
      ifelse(is.finite(z$lower), kind, "none"),
      .acr_chr_or(z, "interval_method", "unknown"),
      rep(if (is.null(x$diagnostics$conf)) NA_real_ else x$diagnostics$conf, nrow(z)),
      rep(ref, nrow(z)), rep(ref_label, nrow(z)),
      .acr_col_or_na(z, "sd"), .acr_col_or_na(z, "mc_se"), as.numeric(n),
      detail, .acr_chr_or(z, "status", "unknown"), language))
  }
  if (inherits(x, "acr_forecast")) {
    check_prob_ref(); z <- x$reliability
    if (!nrow(z)) .acr_abort("Forecast object has no reliability bins to tabulate.")
    strat_cols <- setdiff(names(z), c("bin", "bin_lower", "bin_upper", "n", "sharpness",
                                      "forecast_probability", "observed_frequency", "lower", "upper"))
    # A user-declared threshold replaces the calibration reference (and is
    # labelled as such); the mean forecast probability stays in n_detail.
    fref <- if (is.finite(ref)) rep(ref, nrow(z)) else z$forecast_probability
    flab <- if (is.finite(ref)) rep(ref_label, nrow(z))
            else rep("mean_forecast_probability_in_bin_calibration_reference", nrow(z))
    return(.acr_interp_row(
      paste0(.acr_stratum_label(z, strat_cols), "; bin=[", z$bin_lower, ",", z$bin_upper, "]"),
      "observed_frequency_given_forecast_bin", "probability",
      z$observed_frequency, z$lower, z$upper,
      ifelse(is.finite(z$lower), "confidence_interval", "none"), "wilson",
      rep(if (is.null(x$definitions$conf)) 0.95 else x$definitions$conf, nrow(z)),
      fref, flab,
      sqrt(z$observed_frequency * (1 - z$observed_frequency) / pmax(z$n, 1)),
      rep(NA_real_, nrow(z)), z$n,
      paste0("cases_in_bin; mean_forecast_probability=",
             format(z$forecast_probability, digits = 3),
             "; sharpness=", format(z$sharpness, digits = 3),
             "; skill is not agronomic benefit (declared)"),
      ifelse(z$n >= 10, "ok", "small_bin_n"), language))
  }
  if (inherits(x, "acr_bayes")) {
    check_prob_ref(); z <- x$summary
    bref <- if (is.finite(ref)) rep(ref, nrow(z)) else z$threshold
    blab <- if (is.finite(ref))
      rep("user_declared_threshold_rope_centre", nrow(z))
      else rep("declared_bayes_threshold_rope_centre", nrow(z))
    # Three-way Bayes-vs-ROPE reading, coherent with the object: the HDI is
    # read against the ROPE around the reference, never against the point
    # threshold alone, so an HDI entirely above the point threshold but
    # overlapping the ROPE stays "inconclusive_vs_rope" here exactly as in
    # the object's own `reading` (post-verification fix, 1.2.0.9002).
    rope_lo <- pmax(0, bref - z$rope_delta)
    rope_hi <- pmin(1, bref + z$rope_delta)
    bcode <- ifelse(z$hdi_lower > rope_hi, "above_rope",
             ifelse(z$hdi_upper < rope_lo, "below_rope",
                    "inconclusive_vs_rope"))
    pt <- identical(language, "pt-BR")
    btext <- vapply(seq_len(nrow(z)), function(i) {
      rope_txt <- sprintf("[%.3f, %.3f]", rope_lo[i], rope_hi[i])
      if (bcode[i] == "above_rope") {
        if (pt) sprintf("HDI posterior (intervalo de credibilidade; nao e intervalo de confianca) inteiramente acima do ROPE %s em torno do limiar declarado %.3f: leitura Bayes em tres vias = above_rope.", rope_txt, bref[i])
        else sprintf("Posterior HDI (credible interval; not a confidence interval) entirely above the ROPE %s around the declared threshold %.3f: three-way Bayes reading = above_rope.", rope_txt, bref[i])
      } else if (bcode[i] == "below_rope") {
        if (pt) sprintf("HDI posterior (intervalo de credibilidade; nao e intervalo de confianca) inteiramente abaixo do ROPE %s em torno do limiar declarado %.3f: leitura Bayes em tres vias = below_rope.", rope_txt, bref[i])
        else sprintf("Posterior HDI (credible interval; not a confidence interval) entirely below the ROPE %s around the declared threshold %.3f: three-way Bayes reading = below_rope.", rope_txt, bref[i])
      } else {
        if (pt) sprintf("HDI posterior (intervalo de credibilidade; nao e intervalo de confianca) sobrepoe o ROPE %s em torno do limiar declarado %.3f: leitura Bayes em tres vias = inconclusive_vs_rope. Nao ler como inteiramente acima/abaixo do limiar pontual, mesmo se o HDI estiver de um so lado dele.", rope_txt, bref[i])
        else sprintf("Posterior HDI (credible interval; not a confidence interval) overlaps the ROPE %s around the declared threshold %.3f: three-way Bayes reading = inconclusive_vs_rope. Do not read as entirely above/below the point threshold, even if the HDI lies on one side of it.", rope_txt, bref[i])
      }
    }, character(1))
    stored_note <- if (is.finite(ref) && any(abs(bref - z$threshold) > 1e-12))
      "; P(p>threshold)/P(ROPE)/pd above are the stored quantities at the object's threshold (see ROPE stored), not recomputed at the supplied threshold"
      else ""
    return(.acr_interp_row(
      z$stratum, "posterior_event_probability", "probability",
      z$posterior_mean, z$hdi_lower, z$hdi_upper,
      rep("posterior_hdi", nrow(z)),
      rep(sprintf("beta_binomial_posterior_hdi_prior_%s", x$prior$used), nrow(z)),
      z$conf, bref, blab, z$posterior_sd, z$mc_se, z$n,
      paste0("events=", z$events, "; raw_frequency=",
             format(z$raw_frequency, digits = 3),
             "; P(p>threshold)=", format(z$prob_above_threshold, digits = 3),
             "; P(ROPE)=", format(z$prob_rope, digits = 3),
             "; pd=", format(z$pd, digits = 3), " (", z$pd_direction,
             ", bilateral, not a p-value); bayes_reading=", bcode,
             "; ROPE=[", format(rope_lo, digits = 3), ",",
             format(rope_hi, digits = 3), "]",
             "; ROPE_stored=[", format(z$rope_lower, digits = 3), ",",
             format(z$rope_upper, digits = 3), "]", stored_note),
      z$status, language, reading_code = bcode, reading_text = btext))
  }
  .acr_abort("climaterisk_table() does not support class {.val {class(x)[1]}}; supported: acr_risk, acr_completion, acr_sowing, acr_compound, acr_event (EVA), acr_scenario, acr_uncertainty, acr_forecast, acr_bayes (posterior HDI, never merged with frequentist CI).")
}
