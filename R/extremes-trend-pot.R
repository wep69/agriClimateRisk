# Fase 3: non-stationary GEV (covariate trend, LR test, horizon/PER-type
# level) and peaks-over-threshold GPD with declustering and threshold
# stability diagnostics. Native MLE in base R; no new dependency.

.acr_gev_cdf <- function(z, mu, sigma, xi) {
  if (abs(xi) < 1e-8) return(exp(-exp(-(z - mu) / sigma)))
  t <- 1 + xi * (z - mu) / sigma
  out <- ifelse(t > 0, exp(-pmax(t, 1e-300)^(-1 / xi)), if (xi > 0) 0 else 1)
  pmin(pmax(out, 0), 1)
}
.acr_gev_quantile <- function(p, mu, sigma, xi) {
  yp <- -log(p)
  if (abs(xi) < 1e-8) return(mu - sigma * log(yp))
  mu + sigma / xi * (yp^(-xi) - 1)
}
.acr_gev_rl_at <- function(mu, sigma, xi, period)
  .acr_gev_quantile(1 - 1 / period, mu, sigma, xi)

# Trend GEV: mu = mu0 + mu1 * xc ; log sigma = ls0 + ls1 * xc (ls1 optional).
.acr_gev_trend_nll <- function(par, x, xc, sigma_trend) {
  mu <- par[1] + par[2] * xc
  ls <- if (sigma_trend) par[3] + par[4] * xc else rep(par[3], length(x))
  xi <- par[length(par)]
  sigma <- exp(ls)
  z <- (x - mu) / sigma
  if (abs(xi) < 1e-8) return(sum(ls + z + exp(-z)))
  t <- 1 + xi * z
  if (any(t <= 0)) return(1e10 + sum(pmin(t, 0)^2) * 1e6)
  sum(ls + (1 + 1 / xi) * log(t) + t^(-1 / xi))
}
.acr_gev_trend_fit <- function(x, xc, sigma_trend) {
  best <- NULL
  for (xi0 in c(-0.1, 0.05, 0.25)) {
    start <- if (sigma_trend)
      c(mean(x), 0, log(max(stats::sd(x), 1e-6)), 0, xi0)
    else c(mean(x), 0, log(max(stats::sd(x), 1e-6)), xi0)
    fit <- tryCatch(stats::optim(start, .acr_gev_trend_nll, x = x, xc = xc,
                                 sigma_trend = sigma_trend, method = "BFGS",
                                 hessian = TRUE, control = list(maxit = 600)),
                    error = function(e) NULL)
    if (!is.null(fit) && fit$convergence == 0L &&
        (is.null(best) || fit$value < best$value)) best <- fit
  }
  if (is.null(best)) return(list(status = "optimisation_failed", par = NULL))
  vc <- tryCatch(solve(best$hessian), error = function(e) NULL)
  if (!is.null(vc) && (any(!is.finite(vc)) || any(diag(vc) < 0))) vc <- NULL
  list(status = if (is.null(vc)) "hessian_failed_no_se" else "ok",
       par = best$par, vcov = vc, nll = best$value)
}
.acr_gev_trend_params_at <- function(par, xc_value, sigma_trend) {
  mu <- par[1] + par[2] * xc_value
  ls <- if (sigma_trend) par[3] + par[4] * xc_value else par[3]
  list(mu = mu, sigma = exp(ls), xi = par[length(par)])
}
# PER-type level: constant level whose cumulative exceedance probability
# over the horizon covariate trajectory equals that of a stationary
# T-year level over the same number of years, prod_t G_t(z) = (1 - 1/T)^H.
.acr_per_level <- function(par, horizon_xc, sigma_trend, period) {
  target <- length(horizon_xc) * log(1 - 1 / period)
  f <- function(z) {
    pr <- vapply(horizon_xc, function(xc) {
      pp <- .acr_gev_trend_params_at(par, xc, sigma_trend)
      log(max(.acr_gev_cdf(z, pp$mu, pp$sigma, pp$xi), 1e-300))
    }, numeric(1))
    sum(pr) - target
  }
  mus <- vapply(horizon_xc, function(xc)
    .acr_gev_trend_params_at(par, xc, sigma_trend)$mu, numeric(1))
  sig <- .acr_gev_trend_params_at(par, horizon_xc[1], sigma_trend)$sigma
  lo <- min(mus) - 20 * sig - 10; hi <- max(mus) + 200 * sig + 10
  if (!is.finite(f(lo)) || !is.finite(f(hi)) || f(lo) * f(hi) > 0)
    return(NA_real_)
  tryCatch(stats::uniroot(f, c(lo, hi), tol = 1e-7)$root,
           error = function(e) NA_real_)
}

#' Non-stationary GEV extremes with a covariate trend and horizon risk
#'
#' Fits a generalised extreme value distribution to block maxima (typically
#' one maximum per year/season and stage) with a linear covariate effect on
#' the location, `mu = mu0 + mu1 * (covariate - centre)`, and optionally on
#' `log sigma`. Estimation is native maximum likelihood (multi-start BFGS);
#' the stationary model is fitted alongside and compared by a likelihood
#' ratio test and AIC. Return levels are reported at a declared evaluation
#' covariate value (default: the largest observed covariate, i.e. the most
#' recent year when the covariate is year), with parametric-bootstrap
#' percentile intervals and Monte Carlo SEs; bootstrap refit failures are
#' counted, never hidden.
#'
#' For a declared future horizon (covariate trajectory extrapolated by the
#' median observed step unless `horizon_covariates` is supplied) the output
#' gives, per return period: the cumulative probability of at least one
#' exceedance of the evaluation-covariate return level over the horizon,
#' the expected number of exceedances, and a PER-type level. The PER-type
#' level is defined explicitly here as the constant level `z` whose
#' cumulative exceedance probability over the horizon equals that of a
#' stationary `T`-year level over the same horizon,
#' `prod_t G_t(z) = (1 - 1/T)^H`. It is a plug-in (maximum-likelihood)
#' analogue in the spirit of the predictive equivalent reliability level of
#' Barbaux et al. (2025); it is **not** their Bayesian predictive PER, which
#' also integrates parameter uncertainty, so no exact equivalence is
#' claimed. The bootstrap interval around it is the declared way to see
#' estimation uncertainty here.
#'
#' Guardrails follow Fase 1: fewer than `min_years` blocks (default 20,
#' configurable down to 10) is an error; fewer than 30 warns that shape and
#' rare return levels are unstable and typically biased low in short
#' records. A trend fitted on a short series is an extrapolation assumption,
#' not evidence that the trend will continue.
#'
#' @param x Numeric vector of block maxima (one per block/year).
#' @param covariate Numeric covariate per block (e.g. year). Default:
#'   `1:length(x)`, declared in the output.
#' @param return_periods Return periods in blocks/years (> 1).
#' @param eval_covariate Covariate value at which return levels are
#'   evaluated. Default: maximum observed covariate.
#' @param horizon Number of future blocks in the horizon trajectory.
#' @param horizon_covariates Optional explicit covariate trajectory of
#'   length `horizon`.
#' @param sigma_trend Also fit a linear trend in `log sigma`.
#' @param conf Interval level.
#' @param bootstrap Parametric-bootstrap replicates for intervals
#'   (0 disables intervals, declared in status).
#' @param seed Integer seed; caller RNG preserved.
#' @param min_years Minimum blocks (error below); floor 10.
#' @param warn_years Warn below this many blocks (default 30).
#' @param ... Reserved; must be empty.
#' @return An `acr_extremes_trend` object: `parameters` (estimate/SE/Wald
#'   interval), `lr_test`, `return_levels` (level, bootstrap interval,
#'   MC-SE, status), `horizon` (cumulative risk, expected exceedances,
#'   PER-type level with interval), `data`, `settings`, `diagnostics`,
#'   `provenance`.
#' @seealso [climaterisk_extremes()], [climaterisk_pot()]
#' @references
#' Coles, S. (2001). *An Introduction to Statistical Modeling of Extreme
#' Values*. Springer.
#' Barbaux, M. et al. (2025). Predictive equivalent reliability level.
#' *Weather and Climate Extremes*. doi:10.1016/j.wace.2025.100807
#' (definition adapted here as a plug-in analogue; see Details).
#' @examples
#' set.seed(1)
#' years <- 1985:2024
#' maxima <- 34 + 0.05 * (years - 1985) + rnorm(length(years), 0, 1.8)
#' fit <- climaterisk_extremes_trend(maxima, covariate = years,
#'                                   return_periods = c(10, 20),
#'                                   horizon = 20, bootstrap = 99)
#' fit$lr_test
#' fit$return_levels
#' fit$horizon
#' @export
climaterisk_extremes_trend <- function(x, covariate = NULL,
                                       return_periods = c(10, 20, 50),
                                       eval_covariate = NULL, horizon = 30L,
                                       horizon_covariates = NULL,
                                       sigma_trend = FALSE, conf = 0.95,
                                       bootstrap = 499L, seed = 20261223L,
                                       min_years = 20L, warn_years = 30L, ...) {
  .acr_no_dots(list(...))
  if (!is.numeric(x) || !length(x)) .acr_abort("{.arg x} must be a numeric vector of block maxima.")
  if (anyNA(x) || any(!is.finite(x)))
    .acr_abort("NA/non-finite block maxima are an error ({sum(!is.finite(x))} value(s)); incomplete blocks belong upstream in the completeness rules, not silently dropped here.")
  n <- length(x)
  if (!is.numeric(min_years) || length(min_years) != 1L || min_years < 10 ||
      min_years != as.integer(min_years))
    .acr_abort("{.arg min_years} must be one integer >= 10 (default 20).")
  if (n < min_years)
    .acr_abort("Only {n} block maxima: below min_years={min_years}. A 3-5 parameter GEV on fewer blocks is not defensible; lengthen the series or lower min_years explicitly (floor 10) and declare it.")
  if (n < warn_years)
    .acr_warn("Short series: {n} blocks (< {warn_years}). Shape and rare return levels from <30 blocks are unstable and typically biased low; read the intervals and the LR test, not the point level alone.")
  covariate_declared <- !is.null(covariate)
  if (is.null(covariate)) covariate <- seq_len(n)
  if (!is.numeric(covariate) || length(covariate) != n || any(!is.finite(covariate)))
    .acr_abort("{.arg covariate} must be finite numeric with one value per block maximum.")
  if (length(unique(covariate)) < 3L)
    .acr_abort("{.arg covariate} needs at least 3 distinct values to fit a trend.")
  if (!is.numeric(return_periods) || !length(return_periods) ||
      any(!is.finite(return_periods)) || any(return_periods <= 1))
    .acr_abort("{.arg return_periods} must be finite numbers > 1.")
  conf <- .acr_check_conf(conf)
  if (!is.numeric(horizon) || length(horizon) != 1L || horizon < 1 ||
      horizon != as.integer(horizon))
    .acr_abort("{.arg horizon} must be one positive integer.")
  horizon <- as.integer(horizon)
  if (!is.numeric(bootstrap) || length(bootstrap) != 1L || bootstrap < 0 ||
      bootstrap != as.integer(bootstrap))
    .acr_abort("{.arg bootstrap} must be one non-negative integer.")
  bootstrap <- as.integer(bootstrap)
  if (bootstrap > 0) .acr_check_seed_draws(seed, bootstrap, min_draws = 20L)
  sigma_trend <- isTRUE(sigma_trend)
  centre <- mean(covariate)
  xc <- covariate - centre
  if (is.null(eval_covariate)) eval_covariate <- max(covariate)
  if (!is.numeric(eval_covariate) || length(eval_covariate) != 1L ||
      !is.finite(eval_covariate))
    .acr_abort("{.arg eval_covariate} must be one finite number.")
  if (!is.null(horizon_covariates)) {
    if (!is.numeric(horizon_covariates) || length(horizon_covariates) != horizon ||
        any(!is.finite(horizon_covariates)))
      .acr_abort("{.arg horizon_covariates} must be finite numeric of length horizon={horizon}.")
  } else {
    step <- stats::median(diff(sort(unique(covariate))))
    if (!is.finite(step) || step == 0) step <- 1
    horizon_covariates <- max(covariate) + step * seq_len(horizon)
  }
  horizon_xc <- horizon_covariates - centre
  eval_xc <- eval_covariate - centre

  fit <- .acr_gev_trend_fit(x, xc, sigma_trend)
  if (is.null(fit$par))
    .acr_abort("Non-stationary GEV optimisation failed from all starts; no level is fabricated. Inspect the series (constant values, extreme outliers).")
  stat <- .acr_gev_fit(x)
  if (is.null(stat$params))
    .acr_abort("Stationary GEV optimisation failed; no comparison is fabricated.")
  df_lr <- 1L + as.integer(sigma_trend)
  lr <- max(0, 2 * (stat$nll - fit$nll))
  lr_test <- tibble::tibble(
    statistic = lr, df = df_lr,
    p_value = stats::pchisq(lr, df_lr, lower.tail = FALSE),
    aic_trend = 2 * fit$nll + 2 * length(fit$par),
    aic_stationary = 2 * stat$nll + 2 * 3,
    note = "LR test of covariate trend vs stationary GEV; a non-significant trend is not proof of stationarity, and a significant trend is not proof it will continue.")

  par_names <- if (sigma_trend)
    c("mu_intercept_at_centre", "mu_slope_per_covariate_unit",
      "log_sigma_intercept_at_centre", "log_sigma_slope_per_covariate_unit",
      "shape_xi")
  else c("mu_intercept_at_centre", "mu_slope_per_covariate_unit",
         "log_sigma", "shape_xi")
  se <- if (!is.null(fit$vcov)) sqrt(diag(fit$vcov)) else rep(NA_real_, length(fit$par))
  z <- stats::qnorm(1 - (1 - conf) / 2)
  parameters <- tibble::tibble(
    parameter = par_names, estimate = fit$par, se = se,
    lower = fit$par - z * se, upper = fit$par + z * se, conf = conf,
    interval_method = ifelse(is.finite(se), "wald_hessian", "none_hessian_failed"))

  pp_eval <- .acr_gev_trend_params_at(fit$par, eval_xc, sigma_trend)
  rl_hat <- vapply(return_periods, function(T)
    .acr_gev_rl_at(pp_eval$mu, pp_eval$sigma, pp_eval$xi, T), numeric(1))
  per_hat <- vapply(return_periods, function(T)
    .acr_per_level(fit$par, horizon_xc, sigma_trend, T), numeric(1))

  boot_rl <- boot_per <- NULL; boot_fail <- 0L
  if (bootstrap > 0) {
    reps <- .acr_with_seed(seed, function() {
      rl <- matrix(NA_real_, bootstrap, length(return_periods))
      per <- matrix(NA_real_, bootstrap, length(return_periods))
      fails <- 0L
      for (b in seq_len(bootstrap)) {
        u <- stats::runif(n, 1e-9, 1 - 1e-9)
        sim <- vapply(seq_len(n), function(i) {
          pp <- .acr_gev_trend_params_at(fit$par, xc[i], sigma_trend)
          .acr_gev_quantile(u[i], pp$mu, pp$sigma, pp$xi)
        }, numeric(1))
        fb <- .acr_gev_trend_fit(sim, xc, sigma_trend)
        if (is.null(fb$par)) { fails <- fails + 1L; next }
        pe <- .acr_gev_trend_params_at(fb$par, eval_xc, sigma_trend)
        rl[b, ] <- vapply(return_periods, function(T)
          .acr_gev_rl_at(pe$mu, pe$sigma, pe$xi, T), numeric(1))
        per[b, ] <- vapply(return_periods, function(T)
          .acr_per_level(fb$par, horizon_xc, sigma_trend, T), numeric(1))
      }
      list(rl = rl, per = per, fails = fails)
    })
    boot_rl <- reps$rl; boot_per <- reps$per; boot_fail <- reps$fails
    if (boot_fail > 0)
      .acr_warn("{boot_fail}/{bootstrap} parametric-bootstrap refits failed and are excluded from the intervals (counted in diagnostics); intervals are conditional on successful refits.")
  }
  boot_ci <- function(mat, j) {
    if (is.null(mat)) return(c(NA_real_, NA_real_, NA_real_, 0L))
    v <- mat[, j]; v <- v[is.finite(v)]
    if (length(v) < 20) return(c(NA_real_, NA_real_, NA_real_, length(v)))
    a <- (1 - conf) / 2
    c(stats::quantile(v, a, names = FALSE),
      stats::quantile(v, 1 - a, names = FALSE),
      stats::sd(v) / sqrt(length(v)), length(v))
  }
  rl_rows <- lapply(seq_along(return_periods), function(j) {
    ci <- boot_ci(boot_rl, j)
    tibble::tibble(return_period = return_periods[j],
                   eval_covariate = eval_covariate,
                   return_level = rl_hat[j], lower = ci[1], upper = ci[2],
                   conf = conf, mc_se = ci[3],
                   interval_method = if (bootstrap > 0)
                     "parametric_bootstrap_percentile" else "none_bootstrap_disabled",
                   n_blocks = n,
                   status = if (bootstrap == 0) "no_interval_declared"
                     else if (!is.finite(ci[1])) "bootstrap_interval_unavailable"
                     else if (n < warn_years) "short_series" else "ok")
  })
  horizon_rows <- lapply(seq_along(return_periods), function(j) {
    T <- return_periods[j]; level <- rl_hat[j]
    p_t <- vapply(horizon_xc, function(xcv) {
      pp <- .acr_gev_trend_params_at(fit$par, xcv, sigma_trend)
      1 - .acr_gev_cdf(level, pp$mu, pp$sigma, pp$xi)
    }, numeric(1))
    ci <- boot_ci(boot_per, j)
    tibble::tibble(
      return_period = T, horizon_blocks = horizon,
      horizon_covariate_first = horizon_covariates[1],
      horizon_covariate_last = horizon_covariates[horizon],
      level_evaluated = level,
      cumulative_exceedance_probability = 1 - prod(1 - p_t),
      expected_exceedances = sum(p_t),
      stationary_cumulative_probability = 1 - (1 - 1 / T)^horizon,
      per_type_level = per_hat[j], per_lower = ci[1], per_upper = ci[2],
      conf = conf, per_mc_se = ci[3],
      per_definition = "constant level z with prod_t G_t(z) = (1-1/T)^H over the declared horizon trajectory; plug-in analogue of Barbaux et al. PER, not the Bayesian predictive PER",
      status = if (is.finite(per_hat[j])) "ok" else "per_level_unavailable")
  })

  .acr_new_s3("acr_extremes_trend",
    parameters = parameters, lr_test = lr_test,
    return_levels = tibble::as_tibble(do.call(rbind, rl_rows)),
    horizon = tibble::as_tibble(do.call(rbind, horizon_rows)),
    stationary = list(params = stat$params, nll = stat$nll),
    data = tibble::tibble(covariate = covariate, block_maximum = x),
    settings = list(centre = centre, eval_covariate = eval_covariate,
                    horizon_covariates = horizon_covariates,
                    sigma_trend = sigma_trend, conf = conf,
                    bootstrap = bootstrap, seed = as.integer(seed),
                    covariate_declared = covariate_declared,
                    min_years = as.integer(min_years),
                    warn_years = as.integer(warn_years)),
    diagnostics = list(n_blocks = n, fit_status = fit$status,
                       bootstrap_failures = boot_fail,
                       note = "Return level at a covariate value is a conditional quantile, not a waiting time under non-stationarity. Trend extrapolation over the horizon is an assumption declared by the trajectory."),
    provenance = .acr_provenance("climaterisk_extremes_trend",
                                 .acr_hash(list(x, covariate))))
}

#' @exportS3Method
print.acr_extremes_trend <- function(x, ...) {
  .acr_compact_print(x, "acr_extremes_trend", c(
    paste0("blocks: ", x$diagnostics$n_blocks,
           "  mu slope: ", format(x$parameters$estimate[2], digits = 3),
           "  LR p: ", format(x$lr_test$p_value, digits = 3)),
    paste0("eval covariate: ", x$settings$eval_covariate,
           "  horizon: ", nrow(x$horizon) && x$horizon$horizon_blocks[1])))
  print(x$return_levels, n = nrow(x$return_levels)); invisible(x)
}
#' @exportS3Method
summary.acr_extremes_trend <- function(object, ...) object$return_levels
#' @exportS3Method
as.data.frame.acr_extremes_trend <- function(x, row.names = NULL, optional = FALSE, ...)
  as.data.frame(x$return_levels, row.names = row.names, optional = optional)

# ---- POT / GPD ------------------------------------------------------------

.acr_gpd_nll <- function(par, y) {
  sigma <- exp(par[1]); xi <- par[2]
  if (abs(xi) < 1e-8) return(length(y) * log(sigma) + sum(y) / sigma)
  t <- 1 + xi * y / sigma
  if (any(t <= 0)) return(1e10 + sum(pmin(t, 0)^2) * 1e6)
  length(y) * log(sigma) + (1 + 1 / xi) * sum(log(t))
}
.acr_gpd_fit <- function(y) {
  best <- NULL
  for (xi0 in c(-0.1, 0.05, 0.25)) {
    fit <- tryCatch(stats::optim(c(log(max(mean(y), 1e-6)), xi0), .acr_gpd_nll,
                                 y = y, method = "BFGS", hessian = TRUE,
                                 control = list(maxit = 400)),
                    error = function(e) NULL)
    if (!is.null(fit) && fit$convergence == 0L &&
        (is.null(best) || fit$value < best$value)) best <- fit
  }
  if (is.null(best)) return(list(status = "optimisation_failed", par = NULL))
  vc <- tryCatch(solve(best$hessian), error = function(e) NULL)
  if (!is.null(vc) && (any(!is.finite(vc)) || any(diag(vc) < 0))) vc <- NULL
  list(status = if (is.null(vc)) "hessian_failed_no_se" else "ok",
       sigma = exp(best$par[1]), xi = best$par[2],
       par = best$par, vcov = vc, nll = best$value)
}
# Runs declustering: exceedances separated by more than `gap` consecutive
# non-exceedances start a new cluster; cluster maximum is retained.
.acr_decluster <- function(x, threshold, gap) {
  idx <- which(x > threshold)
  if (!length(idx)) return(list(maxima = numeric(), n_exceedances = 0L,
                                cluster_id = integer()))
  new_cluster <- c(TRUE, diff(idx) > gap + 1L)
  cid <- cumsum(new_cluster)
  maxima <- vapply(split(idx, cid), function(ii) max(x[ii]), numeric(1))
  list(maxima = unname(maxima), n_exceedances = length(idx),
       cluster_id = cid, exceedance_index = idx)
}
.acr_gpd_rl <- function(u, sigma, xi, lambda, period) {
  if (abs(xi) < 1e-8) return(u + sigma * log(period * lambda))
  u + sigma / xi * ((period * lambda)^xi - 1)
}

#' Peaks-over-threshold GPD extremes with declustering and stability checks
#'
#' Fits a generalised Pareto distribution to declustered exceedances of a
#' declared threshold (or declared quantile) by native maximum likelihood.
#' Declustering is by runs: exceedances separated by more than
#' `decluster_gap` consecutive non-exceedances form separate clusters and
#' only the cluster maximum enters the fit, so a multi-day heatwave is one
#' event, not several. Return levels use the cluster rate per year
#' (`clusters / years`, with `years = length(x) / obs_per_year`).
#'
#' Threshold choice is reported, not hidden: `$stability` refits over a grid
#' of threshold quantiles and reports the shape `xi`, the modified scale
#' `sigma_star = sigma - xi * threshold` (approximately constant above a
#' valid threshold), cluster counts and a reference return level at each
#' threshold, so sensitivity to the threshold is part of the output.
#' Intervals are parametric-bootstrap percentile with MC-SEs and counted
#' refit failures. Fewer than `min_clusters` clusters (default 20) warns;
#' fewer than 5 errors. The GPD tail is an asymptotic approximation: levels
#' far beyond the record length are extrapolations whose interval, not point
#' value, is the result.
#'
#' @param x Numeric series (e.g. daily maxima). `NA`s are dropped with a
#'   declared count and break runs (a missing day cannot join two clusters
#'   silently: positions are kept, values are not invented).
#' @param threshold Declared threshold. Default: `threshold_quantile`.
#' @param threshold_quantile Quantile used when `threshold` is `NULL`.
#' @param decluster_gap Runs gap: consecutive non-exceedances needed to
#'   separate clusters.
#' @param return_periods Return periods in years (> 0; levels below the
#'   threshold are flagged when the period is shorter than the cluster
#'   recurrence).
#' @param obs_per_year Observations per year (365.25 for daily data).
#' @param stability_quantiles Threshold-quantile grid for `$stability`.
#' @param conf Interval level.
#' @param bootstrap Parametric-bootstrap replicates (0 disables intervals).
#' @param seed Integer seed; caller RNG preserved.
#' @param min_clusters Warn below this many declustered clusters.
#' @param ... Reserved; must be empty.
#' @return An `acr_pot` object: `parameters`, `return_levels`, `stability`,
#'   `clusters`, `settings`, `diagnostics`, `provenance`.
#' @seealso [climaterisk_extremes()], [climaterisk_extremes_trend()]
#' @references
#' Coles, S. (2001). *An Introduction to Statistical Modeling of Extreme
#' Values*. Springer (GPD, runs declustering, threshold stability).
#' @examples
#' set.seed(2)
#' daily <- 30 + rexp(365 * 15, rate = 1 / 2.5)
#' fit <- climaterisk_pot(daily, threshold_quantile = 0.98,
#'                        return_periods = c(10, 20), bootstrap = 99)
#' fit$parameters
#' fit$return_levels
#' head(fit$stability)
#' @export
climaterisk_pot <- function(x, threshold = NULL, threshold_quantile = 0.95,
                           decluster_gap = 3L,
                           return_periods = c(10, 20, 50),
                           obs_per_year = 365.25,
                           stability_quantiles = seq(0.90, 0.99, by = 0.01),
                           conf = 0.95, bootstrap = 499L,
                           seed = 20261223L, min_clusters = 20L, ...) {
  .acr_no_dots(list(...))
  if (!is.numeric(x) || length(x) < 50L)
    .acr_abort("{.arg x} must be a numeric series of at least 50 observations for POT.")
  n_na <- sum(!is.finite(x))
  if (n_na) .acr_warn("{n_na} NA/non-finite observation(s) in x: positions are kept for declustering runs but values are never invented; the exposure denominator uses all {length(x)} positions.")
  if (!is.numeric(decluster_gap) || length(decluster_gap) != 1L ||
      decluster_gap < 0 || decluster_gap != as.integer(decluster_gap))
    .acr_abort("{.arg decluster_gap} must be one non-negative integer (consecutive non-exceedances separating clusters).")
  decluster_gap <- as.integer(decluster_gap)
  if (!is.numeric(obs_per_year) || length(obs_per_year) != 1L ||
      !is.finite(obs_per_year) || obs_per_year <= 0)
    .acr_abort("{.arg obs_per_year} must be one positive number.")
  if (!is.numeric(return_periods) || !length(return_periods) ||
      any(!is.finite(return_periods)) || any(return_periods <= 0))
    .acr_abort("{.arg return_periods} must be finite positive numbers (years).")
  conf <- .acr_check_conf(conf)
  if (!is.numeric(bootstrap) || length(bootstrap) != 1L || bootstrap < 0 ||
      bootstrap != as.integer(bootstrap))
    .acr_abort("{.arg bootstrap} must be one non-negative integer.")
  bootstrap <- as.integer(bootstrap)
  if (bootstrap > 0) .acr_check_seed_draws(seed, bootstrap, min_draws = 20L)
  xf <- x[is.finite(x)]
  if (is.null(threshold)) {
    threshold_quantile <- .acr_check_prob_scalar(threshold_quantile,
                                                 "threshold_quantile", open = TRUE)
    threshold <- as.numeric(stats::quantile(xf, threshold_quantile, names = FALSE))
    threshold_source <- sprintf("quantile_%g", threshold_quantile)
  } else {
    if (!is.numeric(threshold) || length(threshold) != 1L || !is.finite(threshold))
      .acr_abort("{.arg threshold} must be NULL or one finite number.")
    threshold_source <- "user_declared"
  }
  x_work <- x; x_work[!is.finite(x_work)] <- -Inf
  dec <- .acr_decluster(x_work, threshold, decluster_gap)
  n_clusters <- length(dec$maxima)
  if (n_clusters < 5L)
    .acr_abort("Only {n_clusters} declustered cluster(s) above threshold {format(threshold, digits=4)}: a GPD fit is not defensible. Lower the threshold or lengthen the series; no level is fabricated.")
  if (n_clusters < min_clusters)
    .acr_warn("Only {n_clusters} declustered clusters (< min_clusters={min_clusters}): GPD shape and return levels are unstable; read the stability table and intervals, not the point level.")
  years <- length(x) / obs_per_year
  lambda <- n_clusters / years
  excess <- dec$maxima - threshold
  fit <- .acr_gpd_fit(excess)
  if (is.null(fit$par))
    .acr_abort("GPD optimisation failed from all starts; no level is fabricated.")
  se <- if (!is.null(fit$vcov)) sqrt(diag(fit$vcov)) else c(NA_real_, NA_real_)
  z <- stats::qnorm(1 - (1 - conf) / 2)
  parameters <- tibble::tibble(
    parameter = c("sigma", "shape_xi", "sigma_star_modified_scale",
                  "cluster_rate_per_year"),
    estimate = c(fit$sigma, fit$xi, fit$sigma - fit$xi * threshold, lambda),
    se = c(fit$sigma * se[1], se[2], NA_real_, sqrt(n_clusters) / years),
    threshold = threshold, n_exceedances = dec$n_exceedances,
    n_clusters = n_clusters, years = years)
  parameters$lower <- parameters$estimate - z * parameters$se
  parameters$upper <- parameters$estimate + z * parameters$se
  parameters$conf <- conf

  rl_hat <- vapply(return_periods, function(T)
    .acr_gpd_rl(threshold, fit$sigma, fit$xi, lambda, T), numeric(1))
  boot_rl <- NULL; boot_fail <- 0L
  if (bootstrap > 0) {
    reps <- .acr_with_seed(seed, function() {
      rl <- matrix(NA_real_, bootstrap, length(return_periods)); fails <- 0L
      for (b in seq_len(bootstrap)) {
        u <- stats::runif(n_clusters, 1e-9, 1 - 1e-9)
        y <- if (abs(fit$xi) < 1e-8) -fit$sigma * log(1 - u)
          else fit$sigma / fit$xi * ((1 - u)^(-fit$xi) - 1)
        fb <- .acr_gpd_fit(y)
        if (is.null(fb$par)) { fails <- fails + 1L; next }
        # Cluster-count (rate) uncertainty: Poisson resample of the count.
        lam_b <- stats::rpois(1, n_clusters) / years
        if (lam_b <= 0) { fails <- fails + 1L; next }
        rl[b, ] <- vapply(return_periods, function(T)
          .acr_gpd_rl(threshold, fb$sigma, fb$xi, lam_b, T), numeric(1))
      }
      list(rl = rl, fails = fails)
    })
    boot_rl <- reps$rl; boot_fail <- reps$fails
    if (boot_fail > 0)
      .acr_warn("{boot_fail}/{bootstrap} GPD bootstrap refits failed and are excluded from the intervals (counted in diagnostics).")
  }
  rl_rows <- lapply(seq_along(return_periods), function(j) {
    v <- if (is.null(boot_rl)) numeric() else boot_rl[, j]
    v <- v[is.finite(v)]
    a <- (1 - conf) / 2
    tibble::tibble(
      return_period_years = return_periods[j], return_level = rl_hat[j],
      lower = if (length(v) >= 20) stats::quantile(v, a, names = FALSE) else NA_real_,
      upper = if (length(v) >= 20) stats::quantile(v, 1 - a, names = FALSE) else NA_real_,
      conf = conf,
      mc_se = if (length(v) >= 20) stats::sd(v) / sqrt(length(v)) else NA_real_,
      interval_method = if (bootstrap > 0)
        "parametric_bootstrap_percentile_incl_poisson_rate" else "none_bootstrap_disabled",
      threshold = threshold, n_clusters = n_clusters,
      status = paste(c(
        if (bootstrap == 0) "no_interval_declared",
        if (n_clusters < min_clusters) "few_clusters",
        if (rl_hat[j] < threshold) "level_below_threshold_short_period",
        if (bootstrap > 0 && n_clusters >= min_clusters &&
            rl_hat[j] >= threshold) "ok"), collapse = ";"))
  })

  ref_period <- stats::median(return_periods)
  stab_rows <- lapply(stability_quantiles, function(q) {
    u <- as.numeric(stats::quantile(xf, q, names = FALSE))
    d <- .acr_decluster(x_work, u, decluster_gap)
    if (length(d$maxima) < 5L)
      return(tibble::tibble(threshold_quantile = q, threshold = u,
                            n_exceedances = d$n_exceedances,
                            n_clusters = length(d$maxima),
                            xi = NA_real_, sigma = NA_real_,
                            sigma_star = NA_real_,
                            reference_return_level = NA_real_,
                            reference_period_years = ref_period,
                            status = "too_few_clusters"))
    f <- .acr_gpd_fit(d$maxima - u)
    if (is.null(f$par))
      return(tibble::tibble(threshold_quantile = q, threshold = u,
                            n_exceedances = d$n_exceedances,
                            n_clusters = length(d$maxima),
                            xi = NA_real_, sigma = NA_real_,
                            sigma_star = NA_real_,
                            reference_return_level = NA_real_,
                            reference_period_years = ref_period,
                            status = "optimisation_failed"))
    tibble::tibble(threshold_quantile = q, threshold = u,
                   n_exceedances = d$n_exceedances,
                   n_clusters = length(d$maxima), xi = f$xi, sigma = f$sigma,
                   sigma_star = f$sigma - f$xi * u,
                   reference_return_level = .acr_gpd_rl(
                     u, f$sigma, f$xi, length(d$maxima) / years, ref_period),
                   reference_period_years = ref_period, status = "ok")
  })

  .acr_new_s3("acr_pot",
    parameters = parameters,
    return_levels = tibble::as_tibble(do.call(rbind, rl_rows)),
    stability = tibble::as_tibble(do.call(rbind, stab_rows)),
    clusters = tibble::tibble(cluster_maximum = dec$maxima,
                              excess = excess),
    settings = list(threshold = threshold, threshold_source = threshold_source,
                    decluster_gap = decluster_gap, obs_per_year = obs_per_year,
                    conf = conf, bootstrap = bootstrap,
                    seed = as.integer(seed),
                    min_clusters = as.integer(min_clusters)),
    diagnostics = list(n_obs = length(x), n_na = n_na, years = years,
                       n_exceedances = dec$n_exceedances,
                       n_clusters = n_clusters, fit_status = fit$status,
                       bootstrap_failures = boot_fail,
                       note = "sigma_star = sigma - xi*threshold should be roughly constant and xi stable above a valid threshold; drift in $stability is threshold sensitivity, reported not hidden."),
    provenance = .acr_provenance("climaterisk_pot", .acr_hash(list(x, threshold))))
}

#' @exportS3Method
print.acr_pot <- function(x, ...) {
  .acr_compact_print(x, "acr_pot", c(
    paste0("threshold: ", format(x$settings$threshold, digits = 4),
           " (", x$settings$threshold_source, ")  clusters: ",
           x$diagnostics$n_clusters, "  xi: ",
           format(x$parameters$estimate[2], digits = 3))))
  print(x$return_levels, n = nrow(x$return_levels)); invisible(x)
}
#' @exportS3Method
summary.acr_pot <- function(object, ...) object$return_levels
#' @exportS3Method
as.data.frame.acr_pot <- function(x, row.names = NULL, optional = FALSE, ...)
  as.data.frame(x$return_levels, row.names = row.names, optional = optional)
