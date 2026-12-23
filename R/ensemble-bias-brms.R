# Fase 3: Hawkins-Sutton variance partition, storylines (conditional, no
# probability), bias correction with guardrails (QDM / CDF-t / labelled QM),
# and the optional brms hierarchical logistic layer (Suggests only).

#' Hawkins-Sutton partition of ensemble variance by period
#'
#' Partitions the variance of a risk/value across a climate ensemble into
#' scenario, model, scenario x model interaction and internal (member)
#' components, per period, in the spirit of Hawkins & Sutton (2009).
#' Components are method-of-moments variance components from the balanced
#' two-way layout (scenarios x models x members), so a component can be
#' **negative** when the corresponding mean square is smaller than the
#' interaction mean square: negative components are reported as negative,
#' with `status = "negative_component_not_truncated"`, never truncated to
#' zero in silence (truncation would inflate the remaining fractions).
#' Fractions are component / sum of components and can therefore lie outside
#' `[0, 1]` when a component is negative; that is the honest arithmetic of
#' the estimator at small ensemble sizes, and the raw components are always
#' alongside. If the sum of components is not positive (degenerate design,
#' e.g. a pure interaction checkerboard with no member noise), fractions are
#' undefined: they are `NA` with
#' `status = "fraction_undefined_nonpositive_component_sum"` (appended to any
#' component status) and a warning -- never `NA` fractions under an `"ok"`
#' status, and never invented shares. The design must be balanced (every scenario x model cell with
#' the same number of members, per period); unbalanced input errors with the
#' offending cell counts instead of silently reweighting. A factor with a
#' single level yields an `NA` component with declared status, not zero.
#'
#' The partition describes where ensemble spread comes from; it does not
#' make the ensemble a probability sample of futures, and fractions are not
#' probabilities that a source "causes" the risk.
#'
#' @param data Long data frame with value/period/model/scenario/member
#'   columns.
#' @param value,period,model,scenario,member Column names.
#' @param ... Reserved; must be empty.
#' @return An `acr_partition` object: `components` (period x component:
#'   variance component, fraction, status), `settings`, `diagnostics`,
#'   `provenance`.
#' @seealso [climaterisk_storylines()], [climaterisk_scenario()],
#'   [climaterisk_uncertainty()]
#' @references
#' Hawkins, E. & Sutton, R. (2009). The potential to narrow uncertainty in
#' regional climate predictions. *BAMS* 90:1095-1107.
#' @examples
#' set.seed(5)
#' grid <- expand.grid(period = c("2030s", "2050s"),
#'                     scenario = c("ssp245", "ssp585"),
#'                     model = paste0("GCM", 1:4), member = 1:3)
#' grid$value <- with(grid, 0.2 + 0.05 * (scenario == "ssp585") +
#'   0.08 * (period == "2050s") + rnorm(nrow(grid), 0, 0.03))
#' fit <- climaterisk_partition(grid)
#' fit$components
#' @export
climaterisk_partition <- function(data, value = "value", period = "period",
                                  model = "model", scenario = "scenario",
                                  member = "member", ...) {
  .acr_no_dots(list(...))
  if (!is.data.frame(data)) .acr_abort("{.arg data} must be a long data frame.")
  .acr_required_cols(data, c(value, period, model, scenario, member),
                     "partition data")
  if (!is.numeric(data[[value]]) || anyNA(data[[value]]))
    .acr_abort("{.field {value}} must be numeric without NA; missing members break the balanced design and are never imputed.")
  periods <- sort(unique(as.character(data[[period]])))
  rows <- list()
  for (per in periods) {
    z <- data[as.character(data[[period]]) == per, , drop = FALSE]
    sc <- sort(unique(as.character(z[[scenario]])))
    mo <- sort(unique(as.character(z[[model]])))
    cell <- table(as.character(z[[scenario]]), as.character(z[[model]]))
    if (length(unique(as.integer(cell))) != 1L || any(cell == 0))
      .acr_abort("Unbalanced ensemble in period {per}: scenario x model cell counts are {paste(as.integer(cell), collapse=', ')}. The Hawkins-Sutton method-of-moments partition here needs a balanced design; subset to a balanced sub-ensemble explicitly rather than accepting silent reweighting.")
    m <- as.integer(cell[1]); a <- length(sc); b <- length(mo)
    y <- array(NA_real_, dim = c(a, b, m))
    for (i in seq_len(a)) for (j in seq_len(b)) {
      v <- z[[value]][as.character(z[[scenario]]) == sc[i] &
                      as.character(z[[model]]) == mo[j]]
      y[i, j, ] <- sort(v)
    }
    grand <- mean(y)
    cell_mean <- apply(y, c(1, 2), mean)
    sc_mean <- rowMeans(cell_mean); mo_mean <- colMeans(cell_mean)
    ss_sc <- b * m * sum((sc_mean - grand)^2)
    ss_mo <- a * m * sum((mo_mean - grand)^2)
    ss_int <- m * sum((cell_mean - outer(sc_mean, mo_mean, "+") + grand)^2)
    ss_res <- sum((y - array(cell_mean, dim = c(a, b, m)))^2)
    df_sc <- a - 1; df_mo <- b - 1; df_int <- df_sc * df_mo
    df_res <- a * b * (m - 1)
    ms <- function(ss, df) if (df > 0) ss / df else NA_real_
    ms_sc <- ms(ss_sc, df_sc); ms_mo <- ms(ss_mo, df_mo)
    ms_int <- ms(ss_int, df_int); ms_res <- ms(ss_res, df_res)
    # Method of moments (balanced crossed design, members nested in cells):
    # E[MS_res]=s2_int_member; E[MS_int]=s2_res + m*s2_sxm;
    # E[MS_sc]=s2_res + m*s2_sxm + b*m*s2_sc; E[MS_mo]=... + a*m*s2_mo.
    comp <- c(
      scenario = if (a > 1 && df_int > 0) (ms_sc - ms_int) / (b * m) else NA_real_,
      model = if (b > 1 && df_int > 0) (ms_mo - ms_int) / (a * m) else NA_real_,
      scenario_x_model = if (df_int > 0 && df_res > 0) (ms_int - ms_res) / m else NA_real_,
      internal_member = if (df_res > 0) ms_res else NA_real_)
    total <- if (any(is.finite(comp))) sum(comp[is.finite(comp)]) else NA_real_
    fraction_defined <- is.finite(total) && total > 0
    for (nm in names(comp)) {
      status <- if (!is.finite(comp[nm])) {
        if (nm == "scenario" && a == 1) "single_scenario_not_estimable"
        else if (nm == "model" && b == 1) "single_model_not_estimable"
        else if (nm == "internal_member" && m == 1) "single_member_not_estimable"
        else "not_estimable_design"
      } else if (comp[nm] < 0) "negative_component_not_truncated"
      else "ok"
      # Non-positive (or undefined) component sum: the fraction is NA and
      # the status must say why -- an "ok" row with an NA fraction would
      # hide the degeneracy (post-verification fix, 1.2.0.9002).
      if (!fraction_defined)
        status <- if (identical(status, "ok"))
          "fraction_undefined_nonpositive_component_sum"
          else paste0(status, ";fraction_undefined_nonpositive_component_sum")
      rows[[length(rows) + 1L]] <- tibble::tibble(
        period = per, component = nm, variance_component = unname(comp[nm]),
        fraction = if (is.finite(comp[nm]) && fraction_defined) comp[nm] / total else NA_real_,
        total_variance_components_sum = total,
        n_scenarios = a, n_models = b, n_members_per_cell = m,
        status = status)
    }
  }
  components <- tibble::as_tibble(do.call(rbind, rows))
  if (any(grepl("negative_component_not_truncated", components$status)))
    .acr_warn("Negative variance component(s) in the Hawkins-Sutton partition (reported negative, not truncated): fractions can lie outside [0,1]. This is estimator noise at small ensemble size, not negative uncertainty.")
  if (any(grepl("fraction_undefined_nonpositive_component_sum", components$status)))
    .acr_warn("Hawkins-Sutton component sum is not positive in at least one period (degenerate design): fractions there are undefined and reported as NA with status 'fraction_undefined_nonpositive_component_sum'; read the raw variance components, not invented shares.")
  .acr_new_s3("acr_partition", components = components,
    settings = list(value = value, period = period, model = model,
                    scenario = scenario, member = member,
                    estimator = "balanced_two_way_method_of_moments"),
    diagnostics = list(
      note = "Fractions are shares of ensemble spread, not probabilities and not causal attribution. Negative components are estimator noise and are never truncated silently. When the component sum is not positive, fractions are NA with status 'fraction_undefined_nonpositive_component_sum'."),
    provenance = .acr_provenance("climaterisk_partition",
                                 .acr_hash(list(data[[value]], periods))))
}

#' @exportS3Method
print.acr_partition <- function(x, ...) {
  .acr_compact_print(x, "acr_partition",
                     paste0("periods: ", length(unique(x$components$period))))
  print(x$components, n = nrow(x$components)); invisible(x)
}
#' @exportS3Method
summary.acr_partition <- function(object, ...) object$components
#' @exportS3Method
as.data.frame.acr_partition <- function(x, row.names = NULL, optional = FALSE, ...)
  as.data.frame(x$components, row.names = row.names, optional = optional)

#' Storyline-conditional ensemble summaries (no probability attached)
#'
#' Summarises ensemble values **within** each declared storyline (a
#' physically self-consistent, plausible future) as conditional descriptive
#' statistics: member count, median/mean and within-storyline dispersion
#' quantiles. No probability is attributed to any storyline: the output
#' carries no probability column at all (decision recorded in the Fase 3
#' post-verification, 1.2.0.9002: the earlier all-`NA`
#' `probability_attributed` marker column was removed so the output is
#' literally without a probability column), carries
#' `mode = "storyline_conditional_no_probability"` on every row, and input
#' carrying a `probability` or `weight` column errors, so storyline output
#' cannot be silently mixed with the probabilistic ensemble summary. Use
#' [climaterisk_partition()] / [climaterisk_scenario()] for the probabilistic
#' view and this function for the conditional "if this storyline, then..."
#' view; the two answer different questions.
#'
#' @param data Long data frame with storyline/value (and optional period)
#'   columns, one row per ensemble member.
#' @param storyline,value,period Column names; `period = NULL` for a single
#'   period.
#' @param quantiles Within-storyline dispersion quantiles.
#' @param ... Reserved; must be empty.
#' @return An `acr_storylines` object with `summary`, `settings`,
#'   `diagnostics`, `provenance`.
#' @seealso [climaterisk_partition()], [climaterisk_scenario()]
#' @references
#' Shepherd, T. G. et al. (2018). Storylines: an alternative approach to
#' representing uncertainty in physical aspects of climate change.
#' *Climatic Change* 151:555-571.
#' @examples
#' set.seed(6)
#' d <- data.frame(storyline = rep(c("hot_dry", "warm_wet"), each = 12),
#'                 period = "2050s",
#'                 value = c(rnorm(12, 0.45, 0.05), rnorm(12, 0.25, 0.04)))
#' fit <- climaterisk_storylines(d)
#' fit$summary
#' @export
climaterisk_storylines <- function(data, storyline = "storyline",
                                   value = "value", period = "period",
                                   quantiles = c(0.10, 0.90), ...) {
  .acr_no_dots(list(...))
  if (!is.data.frame(data)) .acr_abort("{.arg data} must be a long data frame.")
  cols <- c(storyline, value, if (!is.null(period)) period)
  .acr_required_cols(data, cols, "storyline data")
  if (any(c("probability", "weight", "weights") %in% names(data)))
    .acr_abort("Storyline input carries a probability/weight column: storylines are conditional and carry no probability. Remove the column explicitly if these are unweighted members, or use climaterisk_scenario()/climaterisk_partition() for the probabilistic view. The two are never mixed silently.")
  if (!is.numeric(data[[value]]) || anyNA(data[[value]]))
    .acr_abort("{.field {value}} must be numeric without NA.")
  if (length(quantiles) != 2L || any(!is.finite(quantiles)) ||
      quantiles[1] < 0 || quantiles[2] > 1 || quantiles[1] >= quantiles[2])
    .acr_abort("{.arg quantiles} must be two increasing numbers in [0,1].")
  per <- if (is.null(period)) rep("all", nrow(data)) else as.character(data[[period]])
  key <- paste(as.character(data[[storyline]]), per, sep = "\r")
  rows <- lapply(sort(unique(key)), function(k) {
    ii <- which(key == k); v <- data[[value]][ii]
    tibble::tibble(
      storyline = as.character(data[[storyline]])[ii[1]], period = per[ii[1]],
      n_members = length(v), median = stats::median(v), mean = mean(v),
      sd_within_storyline = if (length(v) > 1) stats::sd(v) else NA_real_,
      dispersion_lower = as.numeric(stats::quantile(v, quantiles[1], names = FALSE)),
      dispersion_upper = as.numeric(stats::quantile(v, quantiles[2], names = FALSE)),
      dispersion_quantiles = paste(quantiles, collapse = ","),
      interval_type = "within_storyline_dispersion_not_confidence_interval",
      mode = "storyline_conditional_no_probability",
      status = if (length(v) < 3) "few_members" else "ok")
  })
  .acr_new_s3("acr_storylines",
    summary = tibble::as_tibble(do.call(rbind, rows)),
    settings = list(storyline = storyline, value = value, period = period,
                    quantiles = quantiles),
    diagnostics = list(
      note = "Conditional summaries within each storyline. No probability is attributed to any storyline; do not average storylines into a probabilistic estimate."),
    provenance = .acr_provenance("climaterisk_storylines",
                                 .acr_hash(list(data[[value]], key))))
}

#' @exportS3Method
print.acr_storylines <- function(x, ...) {
  .acr_compact_print(x, "acr_storylines", c(
    "mode: storyline_conditional_no_probability (no probability attributed)"))
  print(x$summary, n = nrow(x$summary)); invisible(x)
}
#' @exportS3Method
summary.acr_storylines <- function(object, ...) object$summary
#' @exportS3Method
as.data.frame.acr_storylines <- function(x, row.names = NULL, optional = FALSE, ...)
  as.data.frame(x$summary, row.names = row.names, optional = optional)

# ---- Bias correction ------------------------------------------------------
.acr_emp_quantile_fun <- function(v) {
  v <- sort(v); p <- (seq_along(v) - 0.5) / length(v)
  stats::approxfun(p, v, rule = 2)
}
.acr_emp_cdf_fun <- function(v) {
  v <- sort(v); p <- (seq_along(v) - 0.5) / length(v)
  stats::approxfun(v, p, rule = 2)
}
.acr_run_lengths_above <- function(v, thr) {
  r <- rle(v > thr)
  if (!any(r$values)) return(NA_real_)
  mean(r$lengths[r$values])
}

#' Bias adjustment with guardrails: QDM and CDF-t (QM only labelled)
#'
#' Adjusts a future model series against historical observations and the
#' model's own historical simulation. The default is quantile delta mapping
#' (QDM, Cannon et al. 2015), which preserves the model's projected change
#' at each quantile by construction; `method = "cdft"` is the CDF-t
#' transform of Michelangeli et al. (2009), computed by numerical inversion
#' on an empirical grid (declared approximation). CDF-t preservation is
#' **partial, not total**: it does not promise the QDM quantile-delta
#' identity, and in a location-scale change (obs N(25, 2), model historical
#' N(27, 3), model future N(30, 3.6); mean signal +3) its adjusted mean
#' signal is about 2.56, i.e. roughly 85% of the signal -- the theoretical
#' value of the CDF-t definition for that change, verified in the Fase 3
#' independent check, not an implementation error. The label is therefore
#' qualified: `settings$trend_preservation =
#' "cdft_partial_signal_preservation_measured_in_signal"` (the legacy
#' logical `trend_preserving` stays `TRUE` for CDF-t/QDM and `FALSE` for QM
#' for compatibility, and must be read together with the qualified label),
#' and `$signal` reports the measured `preservation_ratio` /
#' `signal_distortion` for the actual series, which is the authoritative
#' number. Naive quantile mapping
#' (`method = "qm"`) is available only explicitly, is labelled
#' `trend_preserving = FALSE`, and warns: QM transfers the historical bias
#' correction onto the future and does not preserve the climate-change
#' signal, so it is not a defensible default for projections.
#'
#' The climate-change signal (future minus historical) is reported before
#' and after adjustment for the mean and for declared quantiles, so signal
#' distortion is measured, not assumed away. Adjustment is univariate:
#' spells and multivariate (compound hot-dry) dependence are **not**
#' preserved by construction; lag-1 autocorrelation and mean run length
#' above the observed 90th percentile are reported before/after as
#' diagnostics, and the limitation is stored in the output. Optional
#' temporal split validation trains on the first half of the historical
#' period and evaluates distributional metrics on the second half.
#'
#' @param obs_hist Observed historical series.
#' @param mod_hist Model historical series.
#' @param mod_future Model future series to adjust.
#' @param method `"qdm"` (default), `"cdft"`, or `"qm"` (labelled, warns).
#' @param type `"additive"` or `"multiplicative"` (QDM only; ratios guard
#'   near-zero denominators).
#' @param signal_quantiles Quantiles for the before/after signal report.
#' @param validate_split Temporal split validation on the historical period.
#' @param ... Reserved; must be empty.
#' @return An `acr_bias_adjust` object: `adjusted` series, `signal`
#'   (before/after deltas), `diagnostics` (spells/autocorrelation,
#'   limitations), optional `validation`, `settings`, `provenance`.
#' @seealso [climaterisk_scenario()]
#' @references
#' Cannon, A. J., Sobie, S. R. & Murdock, T. Q. (2015). Bias correction of
#' GCM precipitation by quantile mapping: how well do methods preserve
#' changes in quantiles and extremes? *J. Climate* 28:6938-6959.
#' Michelangeli, P.-A., Vrac, M. & Loukos, H. (2009). Probabilistic
#' downscaling approaches. *Geophys. Res. Lett.* 36:L11708 (CDF-t).
#' @examples
#' set.seed(7)
#' obs <- rnorm(2000, 30, 2)
#' mod_h <- rnorm(2000, 28, 2.4)
#' mod_f <- rnorm(2000, 31, 2.8)
#' fit <- climaterisk_bias_adjust(obs, mod_h, mod_f, method = "qdm")
#' fit$signal
#' @export
climaterisk_bias_adjust <- function(obs_hist, mod_hist, mod_future,
                                    method = c("qdm", "cdft", "qm"),
                                    type = c("additive", "multiplicative"),
                                    signal_quantiles = c(0.5, 0.9, 0.95, 0.99),
                                    validate_split = FALSE, ...) {
  .acr_no_dots(list(...))
  method <- .acr_match_arg(method, c("qdm", "cdft", "qm"), "method")
  type <- .acr_match_arg(type, c("additive", "multiplicative"), "type")
  for (nm in c("obs_hist", "mod_hist", "mod_future")) {
    v <- get(nm)
    if (!is.numeric(v) || length(v) < 50L)
      .acr_abort("{.arg {nm}} must be a numeric series of at least 50 values.")
    if (anyNA(v) || any(!is.finite(v)))
      .acr_abort("{.arg {nm}} contains NA/non-finite values ({sum(!is.finite(v))}); bias adjustment on silently dropped values distorts quantiles. Clean upstream and declare.")
  }
  if (method == "qm")
    .acr_warn("method='qm' is naive quantile mapping: it does NOT preserve the model's climate-change signal and is labelled trend_preserving=FALSE. Prefer method='qdm' or 'cdft' for future projections; QM here is for historical-period correction or explicit comparison.")
  if (type == "multiplicative" && method != "qdm")
    .acr_abort("type='multiplicative' is implemented for QDM only; CDF-t/QM are additive-scale transforms here.")

  adjust <- function(obs, mh, mf) {
    q_obs <- .acr_emp_quantile_fun(obs)
    q_mh <- .acr_emp_quantile_fun(mh)
    f_mf <- .acr_emp_cdf_fun(mf)
    f_mh <- .acr_emp_cdf_fun(mh)
    tau <- f_mf(mf)
    if (method == "qdm") {
      if (type == "additive") {
        q_obs(tau) + (mf - q_mh(tau))
      } else {
        denom <- q_mh(tau)
        if (any(abs(denom) < 1e-8))
          .acr_warn("Multiplicative QDM: model historical quantile near zero for {sum(abs(denom) < 1e-8)} value(s); ratios there are unstable and declared in diagnostics.")
        q_obs(tau) * mf / ifelse(abs(denom) < 1e-8, NA_real_, denom)
      }
    } else if (method == "qm") {
      q_obs(f_mh(mf))
    } else {
      # CDF-t: adjusted CDF G(z) = F_obs( F_mod_hist^{-1}( F_mod_future(z) ) );
      # adjusted value inverts G at the future rank of each value. Numerical
      # inversion on an empirical grid (declared approximation).
      grid <- sort(unique(c(mf, obs, mh)))
      g_grid <- .acr_emp_cdf_fun(obs)(q_mh(f_mf(grid)))
      # enforce monotonicity for inversion
      g_grid <- cummax(g_grid)
      keep <- c(TRUE, diff(g_grid) > 0)
      inv <- stats::approxfun(g_grid[keep], grid[keep], rule = 2)
      inv(tau)
    }
  }
  adjusted <- adjust(obs_hist, mod_hist, mod_future)
  if (anyNA(adjusted))
    .acr_warn("{sum(is.na(adjusted))} adjusted value(s) are NA (multiplicative ratio guard); they are explicit NA, never replaced.")

  qs <- sort(unique(c(0, signal_quantiles)))
  sig_rows <- lapply(qs, function(q) {
    getq <- function(v) if (q == 0) mean(v)
      else as.numeric(stats::quantile(v, q, names = FALSE, na.rm = TRUE))
    before <- getq(mod_future) - getq(mod_hist)
    after <- getq(adjusted) - getq(obs_hist)
    tibble::tibble(quantity = if (q == 0) "mean" else sprintf("quantile_%g", q),
                   signal_before_adjustment = before,
                   signal_after_adjustment = after,
                   signal_distortion = after - before,
                   preservation_ratio = if (abs(before) > 1e-12)
                     after / before else NA_real_)
  })
  signal <- tibble::as_tibble(do.call(rbind, sig_rows))
  thr90 <- as.numeric(stats::quantile(obs_hist, 0.90, names = FALSE))
  lag1 <- function(v) {
    v <- v[is.finite(v)]
    if (length(v) < 3 || stats::sd(v) == 0) return(NA_real_)
    stats::cor(v[-length(v)], v[-1])
  }
  trend_preservation <- switch(method,
    qdm = "qdm_preserves_quantile_delta_by_construction",
    cdft = "cdft_partial_signal_preservation_measured_in_signal",
    qm = "qm_not_trend_preserving")
  mean_row <- signal[signal$quantity == "mean", ]
  preservation_note <- sprintf(
    "Trend preservation is qualified, not binary: %s. Measured on this series (mean): signal before %.4g, after %.4g, distortion %.4g, preservation_ratio %s. CDF-t in particular preserves the signal only partially in general (about 85%% of the mean signal in the verified location-scale case); read $signal, not the legacy logical trend_preserving alone.",
    trend_preservation, mean_row$signal_before_adjustment,
    mean_row$signal_after_adjustment, mean_row$signal_distortion,
    if (is.finite(mean_row$preservation_ratio))
      sprintf("%.4g", mean_row$preservation_ratio) else "NA (near-zero signal)")
  diagnostics <- list(
    method = method, trend_preserving = method != "qm",
    trend_preservation = trend_preservation,
    trend_preservation_note = preservation_note,
    lag1_autocorrelation = c(mod_future = lag1(mod_future),
                             adjusted = lag1(adjusted)),
    mean_run_length_above_obs_q90 = c(
      mod_future = .acr_run_lengths_above(mod_future, thr90),
      adjusted = .acr_run_lengths_above(adjusted[is.finite(adjusted)], thr90)),
    obs_q90_threshold = thr90,
    limitation = "Univariate adjustment: spell structure and multivariate/compound dependence are not preserved by construction. Adjusting temperature and precipitation separately destroys their joint hot-dry dependence; compound analysis on adjusted series must declare this. Tail behaviour beyond the historical range uses constant empirical-quantile extrapolation (QDM delta/ratio still carries the model change).")
  validation <- NULL
  if (isTRUE(validate_split)) {
    n_o <- length(obs_hist); n_m <- length(mod_hist)
    h_o <- floor(n_o / 2); h_m <- floor(n_m / 2)
    adj_val <- adjust(obs_hist[seq_len(h_o)], mod_hist[seq_len(h_m)],
                      mod_hist[(h_m + 1):n_m])
    obs_val <- obs_hist[(h_o + 1):n_o]
    metric <- function(v, q) as.numeric(stats::quantile(v, q, names = FALSE,
                                                        na.rm = TRUE))
    validation <- tibble::tibble(
      metric = c("mean_bias", "sd_ratio", "q90_bias", "q95_bias"),
      raw_model = c(mean(mod_hist[(h_m + 1):n_m]) - mean(obs_val),
                    stats::sd(mod_hist[(h_m + 1):n_m]) / stats::sd(obs_val),
                    metric(mod_hist[(h_m + 1):n_m], 0.9) - metric(obs_val, 0.9),
                    metric(mod_hist[(h_m + 1):n_m], 0.95) - metric(obs_val, 0.95)),
      adjusted = c(mean(adj_val, na.rm = TRUE) - mean(obs_val),
                   stats::sd(adj_val, na.rm = TRUE) / stats::sd(obs_val),
                   metric(adj_val, 0.9) - metric(obs_val, 0.9),
                   metric(adj_val, 0.95) - metric(obs_val, 0.95)),
      note = "temporal split: train first half of history, evaluate second half")
  }
  .acr_new_s3("acr_bias_adjust", adjusted = adjusted, signal = signal,
    validation = validation,
    settings = list(method = method, type = type,
                    trend_preserving = method != "qm",
                    trend_preservation = trend_preservation,
                    n_obs_hist = length(obs_hist),
                    n_mod_hist = length(mod_hist),
                    n_mod_future = length(mod_future)),
    diagnostics = diagnostics,
    provenance = .acr_provenance("climaterisk_bias_adjust",
                                 .acr_hash(list(obs_hist, mod_hist, mod_future))))
}

#' @exportS3Method
print.acr_bias_adjust <- function(x, ...) {
  .acr_compact_print(x, "acr_bias_adjust", c(
    paste0("method: ", x$settings$method, "  trend preservation: ",
           if (!is.null(x$settings$trend_preservation))
             x$settings$trend_preservation else x$settings$trend_preserving,
           "  adjusted n: ", length(x$adjusted)),
    "univariate: spells/compound dependence not preserved (see $diagnostics$limitation)"))
  print(x$signal, n = nrow(x$signal)); invisible(x)
}
#' @exportS3Method
summary.acr_bias_adjust <- function(object, ...) object$signal
#' @exportS3Method
as.data.frame.acr_bias_adjust <- function(x, row.names = NULL, optional = FALSE, ...)
  data.frame(adjusted = x$adjusted, row.names = row.names)

# ---- brms layer (Suggests) ------------------------------------------------

#' Hierarchical logistic stage risk via brms (optional, Suggests)
#'
#' Full-Bayes counterpart of [climaterisk_bayes_risk()]: a hierarchical
#' logistic model `events | trials(n) ~ 1 + (1 | group...)` fitted with
#' **brms** (Stan), so hyperparameter uncertainty is propagated instead of
#' plugged in. Priors are explicit and fitted at two declared intercept
#' scales (`prior_scales`) as a sensitivity analysis; group-level standard
#' deviations get `exponential(1)` priors. Convergence diagnostics are
#' mandatory output: maximum R-hat, minimum bulk ESS and divergent
#' transitions per fit, with flags (`rhat > 1.01`, `ess < 400`,
#' divergences > 0) and warnings. Posterior summaries are on the
#' probability scale per group level (response-scale contrasts): posterior
#' mean/median/sd, HDI (`interval_type = "posterior_hdi"`), `P(p >
#' threshold)`, `P(ROPE)` and bilateral `pd`, with MC-SEs floored at
#' `1/draws` and flagged.
#'
#' brms is a Suggests dependency: without it this function errors with
#' installation guidance and points to the dependency-free
#' [climaterisk_bayes_risk()]. Fits can take minutes; `iter`/`chains` are
#' declared arguments, never silently reduced.
#'
#' @param data Data frame with `events`, `n` and grouping columns.
#' @param group Grouping columns for random intercepts (e.g.
#'   `c("stage_id", "site_id")`); must exist in `data`.
#' @param threshold,rope_delta,conf As in [climaterisk_bayes_risk()].
#' @param prior_scales Two intercept prior scales for sensitivity.
#' @param chains,iter MCMC chains/iterations per fit.
#' @param seed Integer seed passed to brms.
#' @param ... Reserved; must be empty.
#' @return An `acr_bayes_brms` object: `summary` (per prior scale x group
#'   level), `diagnostics` (R-hat/ESS/divergences/flags per fit),
#'   `settings`, `provenance`.
#' @seealso [climaterisk_bayes_risk()]
#' @references
#' Burkner, P.-C. (2017). brms: an R package for Bayesian multilevel models
#' using Stan. *Journal of Statistical Software* 80:1-28.
#' @examples
#' counts <- data.frame(stage_id = rep(c("flowering", "grain_fill"), each = 6),
#'                      events = c(2, 3, 1, 4, 2, 3, 0, 1, 2, 1, 0, 2),
#'                      n = rep(20, 12))
#' # The fit compiles Stan models and takes minutes, so it runs
#' # only on explicit opt-in (declared, never silent): set
#' # ACR_RUN_BRMS_EXAMPLE=true with brms installed. The data
#' # preparation above and the guard below always run.
#' if (requireNamespace("brms", quietly = TRUE) &&
#'     identical(Sys.getenv("ACR_RUN_BRMS_EXAMPLE"), "true")) {
#'   fit <- climaterisk_bayes_brms(counts, group = "stage_id")
#'   fit$summary
#'   fit$diagnostics
#' } else {
#'   message("brms example not run (declared): install brms and ",
#'           "set ACR_RUN_BRMS_EXAMPLE=true to fit; the fit ",
#'           "compiles Stan models and takes minutes. ",
#'           "climaterisk_bayes_risk() is the dependency-free ",
#'           "alternative.")
#' }
#' @export
climaterisk_bayes_brms <- function(data, group = "stage_id", threshold = 0.20,
                                   rope_delta = 0.02, conf = 0.95,
                                   prior_scales = c(1, 2.5), chains = 4L,
                                   iter = 4000L, seed = 20261223L, ...) {
  .acr_no_dots(list(...))
  if (!requireNamespace("brms", quietly = TRUE))
    .acr_abort("climaterisk_bayes_brms() needs the optional package brms (Suggests; it compiles Stan models and is not an Imports dependency). Install it with install.packages('brms'), or use climaterisk_bayes_risk() for the dependency-free beta-binomial layer. No approximate substitute is run silently.")
  if (!is.data.frame(data)) .acr_abort("{.arg data} must be a data frame.")
  .acr_required_cols(data, c("events", "n", group), "brms data")
  threshold <- .acr_check_prob_scalar(threshold, "threshold")
  conf <- .acr_check_conf(conf)
  if (length(prior_scales) != 2L || any(!is.finite(prior_scales)) ||
      any(prior_scales <= 0))
    .acr_abort("{.arg prior_scales} must be two positive intercept prior scales (sensitivity is mandatory).")
  if (anyNA(data$events) || anyNA(data$n) || any(data$n < 1) ||
      any(data$events < 0) || any(data$events > data$n))
    .acr_abort("events/n must be complete counts with 0 <= events <= n and n >= 1.")
  for (g in group) data[[g]] <- factor(data[[g]])
  fml <- stats::as.formula(paste(
    "events | trials(n) ~ 1 +",
    paste(sprintf("(1 | %s)", group), collapse = " + ")))
  # Prediction grid: every observed combination of group levels.
  grid <- unique(data[group])
  grid$n <- 1L; grid$events <- 0L
  summaries <- list(); diags <- list()
  for (scale in prior_scales) {
    priors <- c(
      brms::set_prior(sprintf("normal(0, %g)", scale), class = "Intercept"),
      brms::set_prior("exponential(1)", class = "sd"))
    fit <- brms::brm(fml, data = data, family = stats::binomial(),
                     prior = priors, chains = chains, iter = iter,
                     seed = as.integer(seed), refresh = 0)
    draws <- brms::posterior_epred(fit, newdata = grid, re_formula = NULL)
    B <- nrow(draws)
    rows <- lapply(seq_len(nrow(grid)), function(j) {
      d <- draws[, j]
      hdi <- .acr_hdi_draws(d, conf)
      p_above <- mean(d > threshold)
      p_below <- mean(d < threshold)
      lo_r <- max(0, threshold - rope_delta); hi_r <- min(1, threshold + rope_delta)
      p_rope <- mean(d >= lo_r & d <= hi_r)
      mc <- .acr_mc_se_prop(p_above, B)
      tibble::tibble(
        prior_scale = scale,
        stratum = paste(vapply(group, function(g)
          paste0(g, "=", as.character(grid[[g]][j])), character(1)),
          collapse = "; "),
        posterior_mean = mean(d), posterior_median = stats::median(d),
        posterior_sd = stats::sd(d), hdi_lower = hdi[1], hdi_upper = hdi[2],
        interval_type = "posterior_hdi", conf = conf, threshold = threshold,
        rope_delta = rope_delta, prob_above_threshold = p_above,
        prob_rope = p_rope, pd = max(p_above, p_below),
        pd_direction = if (p_above >= p_below) "above_threshold" else "below_threshold",
        mc_se = mc$mc_se, mc_se_floored = mc$floored, n_draws = B,
        reading = if (hdi[1] > hi_r) "above_rope"
          else if (hdi[2] < lo_r) "below_rope" else "inconclusive_vs_rope")
    })
    summaries[[length(summaries) + 1L]] <-
      tibble::as_tibble(do.call(rbind, rows))
    np <- brms::nuts_params(fit)
    divergences <- sum(np$Value[np$Parameter == "divergent__"])
    rhats <- brms::rhat(fit); ess <- brms::neff_ratio(fit)
    # neff_ratio * total draws approximates ESS; report both ratio and draws.
    diag_row <- tibble::tibble(
      prior_scale = scale, max_rhat = max(rhats, na.rm = TRUE),
      min_neff_ratio = min(ess, na.rm = TRUE),
      approx_min_ess = min(ess, na.rm = TRUE) * B,
      divergences = divergences, chains = chains, iter = iter,
      status = paste(c(
        if (max(rhats, na.rm = TRUE) > 1.01) "rhat_above_1.01",
        if (min(ess, na.rm = TRUE) * B < 400) "ess_below_400",
        if (divergences > 0) "divergent_transitions",
        if (max(rhats, na.rm = TRUE) <= 1.01 &&
            min(ess, na.rm = TRUE) * B >= 400 && divergences == 0) "ok"),
        collapse = ";"))
    diags[[length(diags) + 1L]] <- diag_row
    if (diag_row$status != "ok")
      .acr_warn("brms fit at prior_scale={scale} has diagnostic flags: {diag_row$status}. Posterior summaries are returned with the flags, not hidden; increase iter / reparameterise before deciding.")
  }
  .acr_new_s3("acr_bayes_brms",
    summary = tibble::as_tibble(do.call(rbind, summaries)),
    diagnostics = tibble::as_tibble(do.call(rbind, diags)),
    settings = list(group = group, threshold = threshold,
                    rope_delta = rope_delta, conf = conf,
                    prior_scales = prior_scales, chains = chains,
                    iter = iter, seed = as.integer(seed),
                    formula = deparse(fml)),
    provenance = .acr_provenance("climaterisk_bayes_brms",
                                 .acr_hash(list(data$events, data$n))))
}

#' @exportS3Method
print.acr_bayes_brms <- function(x, ...) {
  .acr_compact_print(x, "acr_bayes_brms", c(
    paste0("prior scales: ", paste(x$settings$prior_scales, collapse = ", "),
           "  max R-hat: ", format(max(x$diagnostics$max_rhat), digits = 3),
           "  divergences: ", sum(x$diagnostics$divergences))))
  print(x$summary, n = nrow(x$summary)); invisible(x)
}
#' @exportS3Method
summary.acr_bayes_brms <- function(object, ...) object$summary
#' @exportS3Method
as.data.frame.acr_bayes_brms <- function(x, row.names = NULL, optional = FALSE, ...)
  as.data.frame(x$summary, row.names = row.names, optional = optional)
