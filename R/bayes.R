# Fase 3: Bayesian stage risk (beta-binomial partial pooling, no dependency)
# and shared posterior summaries (HDI / ROPE / pd / MC-SE floor).

# Shortest interval containing `conf` posterior mass for Beta(a, b).
# Own implementation: minimise qbeta(pbeta(l) + conf) - l over l.
# Known cases: Beta(1,1) width == conf; Beta(2,2) symmetric == equal-tailed.
.acr_hdi_beta <- function(a, b, conf = 0.95) {
  if (any(!is.finite(c(a, b))) || a <= 0 || b <= 0)
    .acr_abort("Beta HDI needs finite positive shape parameters.")
  hi_max <- stats::qbeta(1 - conf, a, b)
  if (!is.finite(hi_max) || hi_max <= 0) return(c(0, stats::qbeta(conf, a, b)))
  width <- function(l) stats::qbeta(pmin(stats::pbeta(l, a, b) + conf, 1), a, b) - l
  # Candidate endpoints include the boundaries (monotone densities put the
  # HDI against 0 or 1); optimise the interior as well.
  cand <- c(0, hi_max)
  o <- tryCatch(stats::optimize(width, c(0, hi_max)), error = function(e) NULL)
  if (!is.null(o)) cand <- c(cand, o$minimum)
  l <- cand[which.min(vapply(cand, width, numeric(1)))]
  c(l, stats::qbeta(pmin(stats::pbeta(l, a, b) + conf, 1), a, b))
}

# Empirical HDI from posterior draws (shortest window with conf mass).
.acr_hdi_draws <- function(draws, conf = 0.95) {
  d <- sort(draws[is.finite(draws)])
  if (!length(d)) return(c(NA_real_, NA_real_))
  k <- max(1L, ceiling(conf * length(d)))
  if (k >= length(d)) return(c(d[1], d[length(d)]))
  widths <- d[(k + 1L):length(d)] - d[seq_len(length(d) - k)]
  i <- which.min(widths)
  c(d[i], d[i + k])
}

# Monte Carlo SE of a draw proportion, floored at 1/B and flagged: with
# finite draws a proportion of exactly 0 or 1 never has MC-SE 0.
.acr_mc_se_prop <- function(p, B) {
  raw <- sqrt(pmax(p * (1 - p), 0) / B)
  list(mc_se = pmax(raw, 1 / B), floored = raw < 1 / B)
}

.acr_check_prob_scalar <- function(x, arg, open = FALSE) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) ||
      x < 0 || x > 1 || (open && (x <= 0 || x >= 1)))
    .acr_abort("{.arg {arg}} must be one number in {if (open) '(0,1)' else '[0,1]'}.")
  as.numeric(x)
}
.acr_check_conf <- function(conf) .acr_check_prob_scalar(conf, "conf", open = TRUE)
.acr_check_seed_draws <- function(seed, draws, min_draws = 100L) {
  if (!is.numeric(seed) || length(seed) != 1L || !is.finite(seed) ||
      seed != as.integer(seed))
    .acr_abort("{.arg seed} must be one integer.")
  if (!is.numeric(draws) || length(draws) != 1L || !is.finite(draws) ||
      draws != as.integer(draws) || draws < min_draws)
    .acr_abort("{.arg draws} must be one integer >= {min_draws} (Monte Carlo error is reported, not hidden).")
  invisible(TRUE)
}
.acr_no_dots <- function(dots) {
  if (length(dots))
    .acr_abort("Unknown arguments in ...: {paste(names(dots), collapse=', ')}.")
  invisible(TRUE)
}

# Posterior summary for one Beta(a, b) stratum against threshold/ROPE.
.acr_beta_posterior_row <- function(a, b, threshold, rope_delta, conf, draws_col) {
  B <- length(draws_col)
  hdi <- .acr_hdi_beta(a, b, conf)
  lo_rope <- max(0, threshold - rope_delta); hi_rope <- min(1, threshold + rope_delta)
  p_above <- mean(draws_col > threshold)
  p_below <- mean(draws_col < threshold)
  p_rope <- mean(draws_col >= lo_rope & draws_col <= hi_rope)
  mc1 <- .acr_mc_se_prop(p_above, B); mc2 <- .acr_mc_se_prop(p_rope, B)
  reading <- if (hdi[1] > hi_rope) "above_rope"
    else if (hdi[2] < lo_rope) "below_rope" else "inconclusive_vs_rope"
  list(
    posterior_mean = a / (a + b),
    posterior_median = stats::qbeta(0.5, a, b),
    posterior_sd = sqrt(a * b / ((a + b)^2 * (a + b + 1))),
    hdi_lower = hdi[1], hdi_upper = hdi[2],
    prob_above_threshold = p_above,
    prob_above_threshold_exact = 1 - stats::pbeta(threshold, a, b),
    prob_below_threshold = p_below,
    prob_rope = p_rope,
    prob_rope_exact = stats::pbeta(hi_rope, a, b) - stats::pbeta(lo_rope, a, b),
    pd = max(p_above, p_below),
    pd_direction = if (p_above >= p_below) "above_threshold" else "below_threshold",
    mc_se = mc1$mc_se, mc_se_floored = mc1$floored,
    mc_se_rope = mc2$mc_se, mc_se_rope_floored = mc2$floored,
    reading = reading)
}

#' Bayesian stage risk with beta-binomial partial pooling
#'
#' Estimates the event probability of each stratum (typically a phenological
#' stage) from counts `events` out of `n` exposures, with a beta-binomial
#' hierarchy: stratum probabilities are drawn from a common
#' `Beta(mu * kappa, (1 - mu) * kappa)` prior, so small-`n` strata borrow
#' strength from the ensemble of strata (partial pooling) instead of being
#' read at face value. With `prior = "empirical_bayes"` (default) `mu` and
#' `kappa` are estimated by maximising the marginal beta-binomial likelihood
#' penalised by a declared hyperprior `log(kappa) ~ Normal(log(5), 1)`: the
#' unpenalised MLE sends `kappa` to infinity when strata look homogeneous and
#' collapses every HDI (measured coverage 0.30 at nominal 95%), so the
#' penalty is a guardrail that keeps pooling partial. This is empirical
#' Bayes, declared as such, and it
#' understates hyperparameter uncertainty relative to a full hierarchical
#' model (see [climaterisk_bayes_brms()] for the full-Bayes layer). With
#' `prior = "fixed"` the user declares `prior_mu` and `prior_kappa`;
#' `prior = "jeffreys"` / `"uniform"` use independent Beta(0.5, 0.5) /
#' Beta(1, 1) priors with no pooling. A single stratum cannot identify a
#' hierarchy: empirical Bayes then falls back to Jeffreys with a warning.
#'
#' Every stratum is always reported under at least two further priors in
#' `$sensitivity` (for empirical Bayes: `kappa/2`, `2*kappa`, Jeffreys and
#' uniform), so prior sensitivity is part of the output, not an afterthought.
#' Sensitivity draws reuse the same `seed` for every prior (common random
#' numbers), so differences across priors are not Monte Carlo noise from
#' independent streams; this is declared, not incidental.
#' The interval is a highest-density interval labelled
#' `interval_type = "posterior_hdi"`: it is a posterior credible interval,
#' never a frequentist confidence interval, and [climaterisk_table()] keeps
#' the label distinct. `prob_above_threshold` is `P(p > threshold)` from
#' posterior draws with its Monte Carlo SE (floored at `1/draws` and flagged
#' when floored; the exact beta value is alongside). `prob_rope` is the
#' posterior mass inside the region of practical equivalence
#' `[threshold - rope_delta, threshold + rope_delta]`. `pd` is the bilateral
#' probability of direction against the threshold,
#' `max(P(p > threshold), P(p < threshold))`, in `[0.5, 1]`; it is not a
#' p-value and has no frequentist conversion. The three-way `reading` is
#' declared: `"above_rope"` / `"below_rope"` only when the whole HDI lies
#' outside the ROPE, otherwise `"inconclusive_vs_rope"`.
#'
#' Calibration (Fase 3 simulation, known truth): see the package NEWS and
#' the phase report for measured HDI coverage at small `n` with rare and
#' moderate `p`, with and without pooling; nominal coverage is not promised
#' where the simulation shows undercoverage, in particular empirical-Bayes
#' pooling when strata are strongly heterogeneous.
#'
#' @param x A data frame with columns `events` and `n` (one row per
#'   stratum), or an `acr_risk` object from [climaterisk_probability()]
#'   (its `probability` table supplies `events`/`n` per group; groups with
#'   `n = 0` error, filter `status = "no_valid_exposure"` rows first by
#'   recomputing or passing a data frame).
#' @param threshold Declared decision threshold on the probability scale
#'   (default 0.20, the lowest ZARC-style risk level; always reported).
#' @param rope_delta Half-width of the ROPE around `threshold` (default
#'   0.02, i.e. 2 percentage points; always reported).
#' @param conf HDI level.
#' @param prior `"empirical_bayes"`, `"fixed"`, `"jeffreys"` or `"uniform"`.
#' @param prior_mu,prior_kappa Declared prior mean/concentration for
#'   `prior = "fixed"`.
#' @param draws Posterior draws per stratum (for `P(p > threshold)`, ROPE
#'   and `pd`; mean/median/sd/HDI are analytic beta quantities).
#' @param seed Integer seed; the caller's RNG stream is preserved.
#' @param group_cols Optional stratum label columns of a data-frame input.
#'   Default: recognised grouping columns present in the input
#'   (`hazard_id`, `stage_id`, `stage`, `sowing_key`, `.site_id`, `site_id`),
#'   else a `stratum` column, else row numbers.
#' @param ... Reserved; must be empty.
#' @return An `acr_bayes` object with `summary` (one row per stratum:
#'   counts, raw frequency, prior shapes, posterior mean/median/sd, HDI,
#'   `interval_type`, `P(p > threshold)` with MC-SE, `P(ROPE)`, `pd`,
#'   shrinkage weight, three-way reading, status), `sensitivity` (same
#'   quantities under alternative priors), `draws` (matrix, draws x strata),
#'   `prior`, `settings`, `diagnostics`, `provenance`.
#' @seealso [climaterisk_probability()], [climaterisk_table()],
#'   [climaterisk_bayes_brms()]
#' @references
#' Gelman, A. et al. (2013). *Bayesian Data Analysis*, 3rd ed. CRC Press
#' (beta-binomial hierarchy, empirical Bayes).
#' Kruschke, J. K. (2018). Rejecting or accepting parameter values in
#' Bayesian estimation. *Advances in Methods and Practices in Psychological
#' Science* 1:270-280 (HDI and ROPE).
#' Makowski, D. et al. (2019). Indices of effect existence and significance
#' in the Bayesian framework. *Frontiers in Psychology* 10:2767 (pd).
#' @examples
#' counts <- data.frame(stage_id = c("emergence", "flowering", "grain_fill"),
#'                      events = c(1, 6, 3), n = c(20, 20, 20))
#' fit <- climaterisk_bayes_risk(counts, threshold = 0.20, draws = 4000)
#' fit$summary[, c("stratum", "events", "n", "posterior_mean",
#'                 "hdi_lower", "hdi_upper", "prob_above_threshold",
#'                 "reading")]
#' @export
climaterisk_bayes_risk <- function(x, threshold = 0.20, rope_delta = 0.02,
                                   conf = 0.95,
                                   prior = c("empirical_bayes", "fixed",
                                             "jeffreys", "uniform"),
                                   prior_mu = NULL, prior_kappa = NULL,
                                   draws = 20000L, seed = 20261223L,
                                   group_cols = NULL, ...) {
  .acr_no_dots(list(...))
  prior <- .acr_match_arg(prior, c("empirical_bayes", "fixed", "jeffreys", "uniform"), "prior")
  threshold <- .acr_check_prob_scalar(threshold, "threshold")
  if (!is.numeric(rope_delta) || length(rope_delta) != 1L ||
      !is.finite(rope_delta) || rope_delta < 0 || rope_delta > 0.5)
    .acr_abort("{.arg rope_delta} must be one number in [0, 0.5] (ROPE half-width on the probability scale).")
  conf <- .acr_check_conf(conf)
  .acr_check_seed_draws(seed, draws)

  if (inherits(x, "acr_risk")) {
    z <- x$probability
    if (!all(c("events", "n") %in% names(z)))
      .acr_abort("acr_risk object has no events/n columns in its probability table.")
    if (any(z$n < 1))
      .acr_abort("{sum(z$n < 1)} acr_risk group(s) have n = 0 (status 'no_valid_exposure'); a posterior needs a denominator. Recompute or pass the estimable groups as a data frame; no group is silently dropped.")
    cols <- intersect(c("hazard_id", "stage_id", "sowing_key", ".site_id"), names(z))
    stratum <- .acr_stratum_label(z, cols)
    events <- z$events; n <- z$n
    input_kind <- "acr_risk"
  } else if (is.data.frame(x)) {
    if (!all(c("events", "n") %in% names(x)))
      .acr_abort("Data-frame input needs columns {.field events} and {.field n} (one row per stratum).")
    events <- x$events; n <- x$n
    if (!is.null(group_cols)) {
      miss <- setdiff(group_cols, names(x))
      if (length(miss)) .acr_abort("Unknown group_cols: {paste(miss, collapse=', ')}.")
      stratum <- .acr_stratum_label(x, group_cols)
    } else {
      cols <- intersect(c("hazard_id", "stage_id", "stage", "sowing_key",
                          ".site_id", "site_id"), names(x))
      stratum <- if (length(cols)) .acr_stratum_label(x, cols)
        else if ("stratum" %in% names(x)) as.character(x$stratum)
        else paste0("stratum_", seq_len(nrow(x)))
    }
    input_kind <- "data_frame"
  } else {
    .acr_abort("{.arg x} must be a data frame with events/n columns or an acr_risk object.")
  }
  if (!length(events)) .acr_abort("No strata supplied.")
  if (!is.numeric(events) || !is.numeric(n))
    .acr_abort("{.field events} and {.field n} must be numeric counts.")
  if (anyNA(events) || anyNA(n))
    .acr_abort("NA in events/n is an error, never recoded as zero events: {sum(is.na(events) | is.na(n))} stratum/strata affected. Fix the denominator upstream (invalid exposures belong in n_invalid, not in n).")
  if (any(n < 1)) .acr_abort("Every stratum needs n >= 1 exposure; {sum(n < 1)} stratum/strata have n < 1.")
  if (any(events < 0) || any(events > n))
    .acr_abort("events must lie in [0, n] for every stratum.")
  if (any(abs(events - round(events)) > 1e-8) || any(abs(n - round(n)) > 1e-8))
    .acr_abort("events and n must be whole-number counts.")
  events <- as.integer(round(events)); n <- as.integer(round(n))
  G <- length(events)

  # ---- prior -------------------------------------------------------------
  prior_used <- prior; mu <- NA_real_; kappa <- NA_real_
  hyper_status <- "ok"
  if (prior == "empirical_bayes" && G == 1L) {
    .acr_warn("Single stratum: partial pooling is not identifiable, so no pooling is applied; falling back to the Jeffreys Beta(0.5, 0.5) prior (declared in $prior). Supply several strata for empirical-Bayes pooling.")
    prior_used <- "jeffreys_single_stratum_no_pooling"
  } else if (prior == "empirical_bayes") {
    # Penalised marginal beta-binomial likelihood over (logit mu, log kappa)
    # with declared hyperprior log(kappa) ~ Normal(log(5), 1). The
    # unpenalised MLE sends kappa to infinity when strata look homogeneous,
    # collapsing every HDI around the pooled estimate (measured coverage
    # 0.30 at nominal 95% in the Fase 3 calibration); the penalty is the
    # guardrail that keeps partial pooling partial, and it is declared in
    # $prior$hyperprior.
    nll <- function(par) {
      mu <- stats::plogis(par[1]); kappa <- exp(par[2])
      a <- mu * kappa; b <- (1 - mu) * kappa
      -sum(lchoose(n, events) + lbeta(events + a, n - events + b) - lbeta(a, b)) +
        0.5 * ((par[2] - log(5)) / 1)^2
    }
    p_pool <- sum(events) / sum(n)
    start <- c(stats::qlogis(min(max(p_pool, 0.01), 0.99)), log(10))
    fit <- tryCatch(stats::optim(start, nll, method = "L-BFGS-B",
                                 lower = c(-12, log(0.05)), upper = c(12, log(1e5))),
                    error = function(e) NULL)
    if (is.null(fit) || fit$convergence != 0L) {
      .acr_warn("Empirical-Bayes hyperparameter optimisation failed; falling back to Jeffreys Beta(0.5, 0.5) with no pooling (declared in $prior).")
      prior_used <- "jeffreys_eb_optimisation_failed_no_pooling"
      hyper_status <- "optimisation_failed"
    } else {
      mu <- stats::plogis(fit$par[1]); kappa <- exp(fit$par[2])
      if (kappa >= 0.99e5) hyper_status <- "kappa_at_upper_bound_strata_nearly_identical"
      if (kappa <= 0.06) hyper_status <- "kappa_at_lower_bound_strata_strongly_heterogeneous_pooling_weak"
      if (mu < 1e-4 || mu > 1 - 1e-4) hyper_status <- paste0(hyper_status, ";mu_near_boundary")
    }
  } else if (prior == "fixed") {
    if (is.null(prior_mu) || is.null(prior_kappa))
      .acr_abort("prior='fixed' needs declared prior_mu (in (0,1)) and prior_kappa (> 0).")
    mu <- .acr_check_prob_scalar(prior_mu, "prior_mu", open = TRUE)
    if (!is.numeric(prior_kappa) || length(prior_kappa) != 1L ||
        !is.finite(prior_kappa) || prior_kappa <= 0)
      .acr_abort("{.arg prior_kappa} must be one positive number.")
    kappa <- as.numeric(prior_kappa)
  }
  shapes_for <- function(kind, mu, kappa) {
    switch(kind,
      pooled = c(mu * kappa, (1 - mu) * kappa),
      jeffreys = c(0.5, 0.5),
      uniform = c(1, 1),
      weak_beta_2_2 = c(2, 2))
  }
  main_kind <- if (prior_used %in% c("empirical_bayes", "fixed")) "pooled"
    else if (prior_used == "uniform") "uniform" else "jeffreys"
  main_shapes <- shapes_for(main_kind, mu, kappa)

  # Sensitivity priors: at least two, always.
  sens_defs <- list()
  if (main_kind == "pooled") {
    sens_defs[["pooled_kappa_half"]] <- shapes_for("pooled", mu, kappa / 2)
    sens_defs[["pooled_kappa_double"]] <- shapes_for("pooled", mu, kappa * 2)
    sens_defs[["jeffreys_no_pooling"]] <- shapes_for("jeffreys")
    sens_defs[["uniform_no_pooling"]] <- shapes_for("uniform")
  } else if (main_kind == "jeffreys") {
    sens_defs[["uniform_no_pooling"]] <- shapes_for("uniform")
    sens_defs[["weak_beta_2_2_no_pooling"]] <- shapes_for("weak_beta_2_2")
  } else {
    sens_defs[["jeffreys_no_pooling"]] <- shapes_for("jeffreys")
    sens_defs[["weak_beta_2_2_no_pooling"]] <- shapes_for("weak_beta_2_2")
  }

  summarise <- function(shapes, label, draw_mat) {
    ev <- events; nn <- n
    rows <- lapply(seq_len(G), function(i) {
      a <- shapes[1] + ev[i]; b <- shapes[2] + nn[i] - ev[i]
      r <- .acr_beta_posterior_row(a, b, threshold, rope_delta, conf, draw_mat[, i])
      tibble::tibble(
        stratum = stratum[i], prior_label = label,
        prior_a = shapes[1], prior_b = shapes[2],
        events = ev[i], n = nn[i], raw_frequency = ev[i] / nn[i],
        posterior_a = a, posterior_b = b,
        posterior_mean = r$posterior_mean,
        posterior_median = r$posterior_median,
        posterior_sd = r$posterior_sd,
        hdi_lower = r$hdi_lower, hdi_upper = r$hdi_upper,
        interval_type = "posterior_hdi", conf = conf,
        threshold = threshold, rope_delta = rope_delta,
        rope_lower = max(0, threshold - rope_delta),
        rope_upper = min(1, threshold + rope_delta),
        prob_above_threshold = r$prob_above_threshold,
        prob_above_threshold_exact = r$prob_above_threshold_exact,
        prob_below_threshold = r$prob_below_threshold,
        prob_rope = r$prob_rope, prob_rope_exact = r$prob_rope_exact,
        pd = r$pd, pd_direction = r$pd_direction,
        pd_definition = "max(P(p>threshold),P(p<threshold))_bilateral_not_a_p_value",
        mc_se = r$mc_se, mc_se_floored = r$mc_se_floored,
        mc_se_rope = r$mc_se_rope, mc_se_rope_floored = r$mc_se_rope_floored,
        shrinkage_weight = if (main_kind == "pooled" && label == "main")
          kappa / (kappa + nn[i]) else NA_real_,
        reading = r$reading,
        status = paste(c(
          if (nn[i] < 10) "small_n",
          if (ev[i] == 0) "zero_events",
          if (ev[i] == nn[i]) "all_events",
          if (nn[i] >= 10 && ev[i] > 0 && ev[i] < nn[i]) "ok"),
          collapse = ";"))
    })
    tibble::as_tibble(do.call(rbind, rows))
  }

  draw_all <- function(shapes) {
    .acr_with_seed(seed, function() {
      m <- vapply(seq_len(G), function(i)
        stats::rbeta(draws, shapes[1] + events[i], shapes[2] + n[i] - events[i]),
        numeric(draws))
      if (G == 1L) m <- matrix(m, ncol = 1L)
      colnames(m) <- stratum
      m
    })
  }
  main_draws <- draw_all(main_shapes)
  summary_tbl <- summarise(main_shapes, "main", main_draws)
  sens_rows <- lapply(names(sens_defs), function(nm)
    summarise(sens_defs[[nm]], nm, draw_all(sens_defs[[nm]])))
  sensitivity <- tibble::as_tibble(do.call(rbind, sens_rows))

  if (any(summary_tbl$n < 10))
    .acr_warn("{sum(summary_tbl$n < 10)} stratum/strata have n < 10: the posterior is prior-sensitive there; read $sensitivity and the HDI, not the posterior mean alone.")

  .acr_new_s3("acr_bayes",
    summary = summary_tbl, sensitivity = sensitivity, draws = main_draws,
    prior = list(requested = prior, used = prior_used, mu = mu, kappa = kappa,
                 a = main_shapes[1], b = main_shapes[2],
                 hyperparameter_status = hyper_status,
                 pooling = main_kind == "pooled",
                 empirical_bayes_declared = identical(prior_used, "empirical_bayes"),
                 hyperprior = if (identical(prior_used, "empirical_bayes"))
                   "log(kappa) ~ Normal(log(5), 1) penalised marginal likelihood; unpenalised MLE collapses kappa to infinity under homogeneous strata"
                 else NA_character_),
    settings = list(threshold = threshold, rope_delta = rope_delta, conf = conf,
                    draws = as.integer(draws), seed = as.integer(seed),
                    input_kind = input_kind,
                    reading_rule = "above/below only when the whole HDI lies outside the ROPE; otherwise inconclusive_vs_rope",
                    interval_type = "posterior_hdi"),
    diagnostics = list(
      n_strata = G,
      note = "HDI is a posterior credible interval, not a frequentist confidence interval. Empirical-Bayes hyperparameters are plugged in (their uncertainty is not propagated); prior sensitivity is in $sensitivity. pd is bilateral against the declared threshold and is not a p-value."),
    provenance = .acr_provenance("climaterisk_bayes_risk",
                                 .acr_hash(list(events, n, stratum))))
}

#' @exportS3Method
print.acr_bayes <- function(x, ...) {
  .acr_compact_print(x, "acr_bayes", c(
    paste0("strata: ", nrow(x$summary)),
    paste0("prior used: ", x$prior$used,
           if (isTRUE(x$prior$pooling))
             sprintf(" (mu=%.3f, kappa=%.1f)", x$prior$mu, x$prior$kappa) else ""),
    paste0("threshold: ", x$settings$threshold,
           "  ROPE half-width: ", x$settings$rope_delta,
           "  interval: posterior HDI ", x$settings$conf)))
  print(x$summary[, c("stratum", "events", "n", "posterior_mean",
                      "hdi_lower", "hdi_upper", "prob_above_threshold",
                      "prob_rope", "reading")], n = nrow(x$summary))
  invisible(x)
}
#' @exportS3Method
summary.acr_bayes <- function(object, ...) object$summary
#' @exportS3Method
as.data.frame.acr_bayes <- function(x, row.names = NULL, optional = FALSE, ...)
  as.data.frame(x$summary, row.names = row.names, optional = optional)
