# Fase 3: compound dependence via bivariate copulas (native MLE) and
# split / recency-weighted conformal prediction by group.

# ---- Copulas --------------------------------------------------------------
.acr_copula_loglik <- function(family, par, u, v) {
  eps <- 1e-10
  u <- pmin(pmax(u, eps), 1 - eps); v <- pmin(pmax(v, eps), 1 - eps)
  ll <- switch(family,
    gaussian = {
      rho <- par
      if (abs(rho) >= 0.999) return(-1e10)
      z1 <- stats::qnorm(u); z2 <- stats::qnorm(v)
      -0.5 * log(1 - rho^2) -
        (rho^2 * (z1^2 + z2^2) - 2 * rho * z1 * z2) / (2 * (1 - rho^2))
    },
    frank = {
      th <- par
      if (abs(th) < 1e-6) return(rep(0, length(u)))
      # log c = log|th| + log|1-exp(-th)| - th(u+v)
      #         - 2 log| (1-exp(-th)) - (1-exp(-th u))(1-exp(-th v)) |
      log(abs(th)) + log(abs(1 - exp(-th))) - th * (u + v) -
        2 * log(abs((1 - exp(-th)) - (1 - exp(-th * u)) * (1 - exp(-th * v))))
    },
    clayton = {
      th <- par
      if (th <= 0) return(-1e10)
      log(1 + th) - (1 + th) * (log(u) + log(v)) -
        (2 + 1 / th) * log(u^(-th) + v^(-th) - 1)
    },
    gumbel = {
      th <- par
      if (th < 1) return(-1e10)
      a <- -log(u); b <- -log(v)
      s <- (a^th + b^th)^(1 / th)
      -s - log(u) - log(v) + (th - 1) * (log(a) + log(b)) +
        (1 / th - 2) * log(a^th + b^th) + log(s + th - 1)
    })
  if (any(!is.finite(ll))) return(-1e10)
  sum(ll)
}
.acr_copula_fit <- function(family, u, v) {
  bounds <- switch(family, gaussian = c(-0.99, 0.99), frank = c(-30, 30),
                   clayton = c(1e-4, 30), gumbel = c(1, 30))
  starts <- switch(family, gaussian = c(-0.3, 0.3, 0.7),
                   frank = c(-3, 3, 8), clayton = c(0.2, 1, 3),
                   gumbel = c(1.1, 1.5, 2.5))
  best <- NULL
  for (s in starts) {
    o <- tryCatch(stats::optim(s, function(p) -.acr_copula_loglik(family, p, u, v),
                               method = "L-BFGS-B", lower = bounds[1],
                               upper = bounds[2]),
                  error = function(e) NULL)
    if (!is.null(o) && (is.null(best) || o$value < best$value)) best <- o
  }
  if (is.null(best)) return(list(family = family, par = NA_real_, loglik = NA_real_))
  list(family = family, par = best$par, loglik = -best$value)
}
.acr_copula_cdf <- function(family, par, u, v) {
  switch(family,
    gaussian = {
      if (abs(par) < 1e-10) return(u * v)
      stats::integrate(function(s)
        stats::pnorm((stats::qnorm(v) - par * stats::qnorm(pmin(pmax(s, 1e-10), 1 - 1e-10))) /
                       sqrt(1 - par^2)),
        lower = 0, upper = u, rel.tol = 1e-9)$value
    },
    frank = {
      th <- par
      if (abs(th) < 1e-8) return(u * v)
      -1 / th * log(1 + (exp(-th * u) - 1) * (exp(-th * v) - 1) / (exp(-th) - 1))
    },
    clayton = (u^(-par) + v^(-par) - 1)^(-1 / par),
    gumbel = exp(-((-log(u))^par + (-log(v))^par)^(1 / par)))
}
.acr_copula_tau <- function(family, par) {
  switch(family,
    gaussian = 2 / pi * asin(par),
    frank = {
      th <- par
      if (abs(th) < 1e-6) return(0)
      d1 <- stats::integrate(function(t) t / (exp(t) - 1),
                             lower = 1e-9, upper = abs(th))$value / abs(th)
      sign(th) * (1 - 4 / abs(th) + 4 * d1 / abs(th))
    },
    clayton = par / (par + 2),
    gumbel = 1 - 1 / par)
}
.acr_copula_lambda <- function(family, par) {
  switch(family,
    gaussian = c(lower = 0, upper = 0),
    frank = c(lower = 0, upper = 0),
    clayton = c(lower = 2^(-1 / par), upper = 0),
    gumbel = c(lower = 0, upper = 2 - 2^(1 / par)))
}

#' Compound dependence between two hazards via bivariate copulas
#'
#' Quantifies joint exceedance of two paired continuous hazards (for example
#' a heat index and a dryness index per stage/year) beyond what independence
#' or either hazard alone implies. Dependence is modelled on
#' pseudo-observations `rank/(n+1)` with four one-parameter copula families
#' fitted by native maximum likelihood (Gaussian, Frank, Clayton, Gumbel;
#' no external copula package). Family choice is by AIC and is declared as
#' **selection, not truth**: all fitted families, their AIC weights, implied
#' Kendall tau and implied tail-dependence coefficients `lambda_L` /
#' `lambda_U` are reported, because Gaussian and Frank have exactly zero
#' tail dependence and can understate joint extremes even at high
#' correlation. When the AIC-selected family has `lambda_U = 0` the function
#' warns explicitly.
#'
#' The joint exceedance probability at declared marginal quantiles is
#' reported for every family, for the selected family with a paired-bootstrap
#' interval (families are re-selected inside each bootstrap replicate, so
#' selection uncertainty is included; MC-SE reported), for the empirical
#' joint frequency with a Wilson interval, and under independence. The
#' increment over independence and the conditional probability given the
#' first hazard's exceedance are part of the output: the compound increment,
#' not correlation alone, is the decision-relevant quantity.
#'
#' Clayton and Gumbel as implemented here model positive dependence only; a
#' negative empirical tau triggers a warning and those families will sit at
#' their independence boundary. Ties are handled by average ranks and
#' declared (heavy ties, e.g. zero-inflated rainfall, distort
#' pseudo-observations; jittering is never applied silently).
#'
#' @param x Numeric vector, or a data frame with two numeric columns
#'   (then `y` must be `NULL`).
#' @param y Numeric vector paired with `x`.
#' @param quantile Marginal exceedance quantile(s): one number (same for
#'   both hazards) or two.
#' @param families Copula families to fit.
#' @param conf Interval level.
#' @param bootstrap Paired-bootstrap replicates (0 disables the interval).
#' @param seed Integer seed; caller RNG preserved.
#' @param labels Hazard labels for reporting.
#' @param ... Reserved; must be empty.
#' @return An `acr_dependence` object: `families` (parameter, loglik, AIC,
#'   weight, implied tau, lambda_L/lambda_U, joint exceedance),
#'   `joint` (selected/empirical/independence rows with intervals and
#'   increments), `settings`, `diagnostics`, `provenance`.
#' @seealso [climaterisk_compound()]
#' @references
#' Nelsen, R. B. (2006). *An Introduction to Copulas*, 2nd ed. Springer.
#' Joe, H. (2014). *Dependence Modeling with Copulas*. CRC Press.
#' @examples
#' set.seed(3)
#' n <- 120
#' z <- rnorm(n)
#' heat <- z + rnorm(n, 0, 0.7)
#' dry <- 0.8 * z + rnorm(n, 0, 0.7)
#' fit <- climaterisk_dependence(heat, dry, quantile = 0.90, bootstrap = 99)
#' fit$families
#' fit$joint
#' @export
climaterisk_dependence <- function(x, y = NULL, quantile = 0.90,
                                   families = c("gaussian", "frank",
                                                "clayton", "gumbel"),
                                   conf = 0.95, bootstrap = 999L,
                                   seed = 20261223L,
                                   labels = c("hazard_1", "hazard_2"), ...) {
  .acr_no_dots(list(...))
  if (is.data.frame(x)) {
    if (!is.null(y)) .acr_abort("Supply either a two-column data frame or x/y vectors, not both.")
    num <- names(x)[vapply(x, is.numeric, logical(1))]
    if (length(num) != 2L)
      .acr_abort("Data-frame input needs exactly two numeric columns (found {length(num)}).")
    labels <- num; y <- x[[num[2]]]; x <- x[[num[1]]]
  }
  if (!is.numeric(x) || !is.numeric(y) || length(x) != length(y))
    .acr_abort("{.arg x} and {.arg y} must be paired numeric vectors of equal length.")
  if (!length(quantile) %in% 1:2 || any(!is.finite(quantile)) ||
      any(quantile <= 0 | quantile >= 1))
    .acr_abort("{.arg quantile} must be one or two numbers in (0,1).")
  q <- if (length(quantile) == 1L) rep(quantile, 2) else quantile
  families <- unique(families)
  bad <- setdiff(families, c("gaussian", "frank", "clayton", "gumbel"))
  if (length(bad) || !length(families))
    .acr_abort("Unknown copula families: {paste(bad, collapse=', ')}. Supported: gaussian, frank, clayton, gumbel.")
  conf <- .acr_check_conf(conf)
  if (!is.numeric(bootstrap) || length(bootstrap) != 1L || bootstrap < 0 ||
      bootstrap != as.integer(bootstrap))
    .acr_abort("{.arg bootstrap} must be one non-negative integer.")
  bootstrap <- as.integer(bootstrap)
  if (bootstrap > 0) .acr_check_seed_draws(seed, bootstrap, min_draws = 20L)
  ok <- is.finite(x) & is.finite(y)
  n_dropped <- sum(!ok)
  if (n_dropped)
    .acr_warn("{n_dropped} incomplete pair(s) dropped (declared); dependence is estimated on {sum(ok)} complete pairs. Pairing is never imputed.")
  x <- x[ok]; y <- y[ok]; n <- length(x)
  if (n < 20L)
    .acr_abort("Only {n} complete pairs: copula tail statements need at least 20 pairs (and far more for rare quantiles). No joint probability is fabricated.")
  if (n < 50L)
    .acr_warn("Only {n} complete pairs (< 50): copula selection and joint exceedance at quantile {q[1]} are unstable; read all families and the bootstrap interval.")
  ties <- c(sum(duplicated(x)), sum(duplicated(y)))
  if (any(ties > 0.1 * n))
    .acr_warn("Heavy ties ({ties[1]} and {ties[2]} duplicated values): average-rank pseudo-observations are distorted by discreteness (e.g. zero-inflated series). No jitter is applied silently; interpret joint exceedance with caution.")
  u <- rank(x, ties.method = "average") / (n + 1)
  v <- rank(y, ties.method = "average") / (n + 1)
  tau_emp <- suppressWarnings(stats::cor(x, y, method = "kendall"))
  if (is.finite(tau_emp) && tau_emp < 0)
    .acr_warn("Negative empirical Kendall tau ({format(tau_emp, digits=3)}): Clayton/Gumbel here model positive dependence only and will sit at their independence boundary.")

  joint_of <- function(family, par)
    1 - q[1] - q[2] + .acr_copula_cdf(family, par, q[1], q[2])
  fits <- lapply(families, function(f) .acr_copula_fit(f, u, v))
  fam_rows <- lapply(fits, function(f) {
    lam <- .acr_copula_lambda(f$family, f$par)
    tibble::tibble(family = f$family, parameter = f$par, loglik = f$loglik,
                   aic = 2 - 2 * f$loglik,
                   tau_implied = .acr_copula_tau(f$family, f$par),
                   lambda_lower = unname(lam["lower"]),
                   lambda_upper = unname(lam["upper"]),
                   joint_exceedance = joint_of(f$family, f$par))
  })
  fam <- tibble::as_tibble(do.call(rbind, fam_rows))
  fam$aic_weight <- exp(-(fam$aic - min(fam$aic)) / 2)
  fam$aic_weight <- fam$aic_weight / sum(fam$aic_weight)
  fam$selected <- fam$aic == min(fam$aic)
  sel <- fam$family[fam$selected][1]
  sel_joint <- fam$joint_exceedance[fam$selected][1]
  sel_lambda_u <- fam$lambda_upper[fam$selected][1]
  if (sel_lambda_u == 0)
    .acr_warn("AIC-selected family '{sel}' has zero upper tail dependence (lambda_U = 0): joint extremes do not cluster asymptotically under this family, which can understate compound risk at rarer quantiles than fitted. Compare the Gumbel row and the empirical joint frequency before deciding.")
  fam$status <- ifelse(fam$lambda_upper == 0, "zero_upper_tail_dependence", "ok")

  k_emp <- sum(x > stats::quantile(x, q[1], names = FALSE) &
               y > stats::quantile(y, q[2], names = FALSE))
  emp <- k_emp / n
  emp_ci <- .acr_wilson(k_emp, n, conf)
  indep <- (1 - q[1]) * (1 - q[2])

  boot_joint <- numeric(); boot_sel <- character()
  if (bootstrap > 0) {
    reps <- .acr_with_seed(seed, function() {
      bj <- rep(NA_real_, bootstrap); bs <- rep(NA_character_, bootstrap)
      for (b in seq_len(bootstrap)) {
        ii <- sample.int(n, n, replace = TRUE)
        ub <- rank(x[ii], ties.method = "average") / (n + 1)
        vb <- rank(y[ii], ties.method = "average") / (n + 1)
        fb <- lapply(families, function(f) .acr_copula_fit(f, ub, vb))
        aics <- vapply(fb, function(f) 2 - 2 * f$loglik, numeric(1))
        j <- which.min(aics)
        bs[b] <- fb[[j]]$family
        bj[b] <- joint_of(fb[[j]]$family, fb[[j]]$par)
      }
      list(joint = bj, selected = bs)
    })
    boot_joint <- reps$joint[is.finite(reps$joint)]
    boot_sel <- reps$selected
  }
  a <- (1 - conf) / 2
  joint <- tibble::tibble(
    quantity = c("joint_exceedance_selected_copula",
                 "joint_exceedance_empirical",
                 "joint_exceedance_independence"),
    estimate = c(sel_joint, emp, indep),
    lower = c(if (length(boot_joint) >= 20)
                stats::quantile(boot_joint, a, names = FALSE) else NA_real_,
              emp_ci[1, "lower"], NA_real_),
    upper = c(if (length(boot_joint) >= 20)
                stats::quantile(boot_joint, 1 - a, names = FALSE) else NA_real_,
              emp_ci[1, "upper"], NA_real_),
    conf = conf,
    mc_se = c(if (length(boot_joint) >= 20)
                stats::sd(boot_joint) / sqrt(length(boot_joint)) else NA_real_,
              NA_real_, NA_real_),
    interval_method = c(if (bootstrap > 0)
                          "paired_bootstrap_percentile_with_reselection"
                        else "none_bootstrap_disabled",
                        "wilson", "none_analytic"),
    increment_over_independence = c(sel_joint - indep, emp - indep, 0),
    ratio_over_independence = c(sel_joint / indep, emp / indep, 1),
    conditional_on_first = c(sel_joint / (1 - q[1]), emp / (1 - q[1]),
                             1 - q[2]),
    single_hazard_probability = c(1 - q[1], 1 - q[1], 1 - q[1]),
    n_pairs = n,
    status = c(if (sel_lambda_u == 0)
                 "selected_family_zero_upper_tail_dependence" else "ok",
               if (k_emp < 5) "few_empirical_joint_events" else "ok",
               "reference"))
  sel_freq <- if (length(boot_sel))
    sort(table(boot_sel) / length(boot_sel), decreasing = TRUE) else NULL

  .acr_new_s3("acr_dependence",
    families = fam, joint = joint,
    pseudo = tibble::tibble(u = u, v = v),
    settings = list(quantile = q, labels = labels, conf = conf,
                    bootstrap = bootstrap, seed = as.integer(seed),
                    selected_family = sel,
                    selection_rule = "minimum AIC among fitted families; selection, not truth"),
    diagnostics = list(n_pairs = n, n_dropped = n_dropped,
                       tau_empirical = tau_emp, ties = ties,
                       bootstrap_selection_frequency = sel_freq,
                       note = "AIC weights measure relative fit among the four families, not the probability that a family is true. Zero lambda_U (Gaussian/Frank) means no asymptotic clustering of joint extremes."),
    provenance = .acr_provenance("climaterisk_dependence",
                                 .acr_hash(list(x, y, q))))
}

#' @exportS3Method
print.acr_dependence <- function(x, ...) {
  .acr_compact_print(x, "acr_dependence", c(
    paste0("pairs: ", x$diagnostics$n_pairs, "  tau: ",
           format(x$diagnostics$tau_empirical, digits = 3),
           "  selected (AIC): ", x$settings$selected_family),
    paste0("joint exceedance at q=", x$settings$quantile[1], ": ",
           format(x$joint$estimate[1], digits = 3),
           " vs independence ", format(x$joint$estimate[3], digits = 3))))
  print(x$families, n = nrow(x$families)); invisible(x)
}
#' @exportS3Method
summary.acr_dependence <- function(object, ...) object$joint
#' @exportS3Method
as.data.frame.acr_dependence <- function(x, row.names = NULL, optional = FALSE, ...)
  as.data.frame(x$joint, row.names = row.names, optional = optional)

# ---- Conformal ------------------------------------------------------------

#' Split and recency-weighted conformal intervals, by stage/group
#'
#' Builds distribution-free prediction intervals from calibration residuals
#' `|outcome - prediction|`: the interval is `prediction +/- q`, where `q`
#' is the `ceil((n_cal + 1) * (1 - alpha))`-th smallest calibration score
#' (split conformal). With `method = "weighted"` calibration scores are
#' weighted by recency, `decay^(reference_time - time)`, in the
#' weighted-exchangeability form of Tibshirani et al. (2019), including the
#' test point's own weight as an atom at infinity; `decay` must be declared
#' (no silent default tuning). When a `group` column is present (typically
#' phenological stage), each group gets its own quantile when it has at
#' least `min_calibration` calibration rows, otherwise the pooled quantile
#' is used and the fallback is declared in `status` with a warning:
#' marginal coverage can hide conditional failure, so empirical coverage is
#' reported overall and per group whenever test outcomes are supplied
#' (they are used only for evaluation, never to build the intervals).
#'
#' The guarantee is marginal coverage `>= 1 - alpha` under exchangeability
#' of calibration and test cases. Climate non-stationarity breaks
#' exchangeability: under a trend, unweighted split conformal calibrated on
#' the past will undercover the future, and recency weighting only helps
#' under its declared weight model. This caveat is stored in the output and
#' printed; measured coverage under a trend is in the Fase 3 calibration
#' report. For probability outcomes (`outcome_type = "probability"`, binary
#' outcome, predicted probability) intervals are clipped to `[0, 1]` and
#' labelled as residual intervals, not classification sets.
#'
#' @param data Data frame with columns `prediction`, `outcome` (may be `NA`
#'   for test rows), `split` (`"calibration"` / `"test"`), and optionally
#'   `group` and `time`.
#' @param alpha Miscoverage level; target coverage `1 - alpha`.
#' @param method `"split"` or `"weighted"` (recency weights; needs `time`
#'   and declared `decay`).
#' @param decay Per-time-unit recency decay in (0, 1] for weighted conformal.
#' @param group_col,time_col Column names; `NULL` disables grouping/time.
#' @param min_calibration Minimum calibration rows for a group-specific
#'   quantile (and warning threshold for the pooled calibration set).
#' @param outcome_type `"continuous"` or `"probability"`.
#' @param ... Reserved; must be empty.
#' @return An `acr_conformal` object: `intervals` (per test row),
#'   `coverage` (overall and per group, with Wilson interval), `quantiles`
#'   (per group/pooled), `settings`, `diagnostics` (including the
#'   exchangeability caveat), `provenance`.
#' @seealso [climaterisk_forecast()]
#' @references
#' Vovk, V., Gammerman, A. & Shafer, G. (2005). *Algorithmic Learning in a
#' Random World*. Springer.
#' Tibshirani, R. J. et al. (2019). Conformal prediction under covariate
#' shift. *Advances in Neural Information Processing Systems* 32.
#' Lei, J. et al. (2018). Distribution-free predictive inference for
#' regression. *JASA* 113:1094-1111.
#' @examples
#' set.seed(4)
#' mk <- function(n, stage, split) data.frame(
#'   prediction = rnorm(n, 30, 2), group = stage, split = split)
#' cal <- mk(120, "flowering", "calibration")
#' cal$outcome <- cal$prediction + rnorm(nrow(cal), 0, 1.5)
#' tst <- mk(60, "flowering", "test")
#' tst$outcome <- tst$prediction + rnorm(nrow(tst), 0, 1.5)
#' fit <- climaterisk_conformal(rbind(cal, tst), alpha = 0.10)
#' fit$coverage
#' head(fit$intervals)
#' @export
climaterisk_conformal <- function(data, alpha = 0.10,
                                  method = c("split", "weighted"),
                                  decay = NULL, group_col = "group",
                                  time_col = "time",
                                  min_calibration = 20L,
                                  outcome_type = c("continuous", "probability"),
                                  ...) {
  .acr_no_dots(list(...))
  method <- .acr_match_arg(method, c("split", "weighted"), "method")
  outcome_type <- .acr_match_arg(outcome_type, c("continuous", "probability"),
                                 "outcome_type")
  if (!is.data.frame(data)) .acr_abort("{.arg data} must be a data frame.")
  .acr_required_cols(data, c("prediction", "outcome", "split"), "conformal data")
  alpha <- .acr_check_prob_scalar(alpha, "alpha", open = TRUE)
  if (!all(data$split %in% c("calibration", "test")))
    .acr_abort("{.field split} must contain only 'calibration' and 'test'.")
  if (!is.numeric(data$prediction) || anyNA(data$prediction))
    .acr_abort("{.field prediction} must be numeric without NA.")
  cal <- data[data$split == "calibration", , drop = FALSE]
  tst <- data[data$split == "test", , drop = FALSE]
  if (!nrow(tst)) .acr_abort("No test rows: nothing to build intervals for.")
  if (anyNA(cal$outcome) || !is.numeric(cal$outcome))
    .acr_abort("Calibration outcomes must be numeric without NA ({sum(is.na(cal$outcome))} NA); calibration rows with unknown outcome cannot calibrate anything.")
  if (outcome_type == "probability") {
    if (any(data$prediction < 0 | data$prediction > 1))
      .acr_abort("outcome_type='probability' needs predictions in [0,1].")
    if (!all(cal$outcome %in% c(0, 1)))
      .acr_abort("outcome_type='probability' needs binary 0/1 calibration outcomes.")
  }
  has_group <- !is.null(group_col) && group_col %in% names(data)
  if (!is.null(group_col) && !group_col %in% names(data))
    .acr_warn("group_col '{group_col}' not in data: pooled conformal only, no per-stage coverage. Declare group_col=NULL to silence.")
  groups_cal <- if (has_group) as.character(cal[[group_col]]) else rep("all", nrow(cal))
  groups_tst <- if (has_group) as.character(tst[[group_col]]) else rep("all", nrow(tst))
  if (anyNA(groups_cal) || anyNA(groups_tst))
    .acr_abort("NA group labels are an error; an ungrouped case cannot borrow a group quantile silently.")
  if (method == "weighted") {
    if (is.null(decay))
      .acr_abort("method='weighted' needs a declared decay in (0,1] per time unit; recency weighting is a modelling choice, not a default.")
    if (!is.numeric(decay) || length(decay) != 1L || !is.finite(decay) ||
        decay <= 0 || decay > 1)
      .acr_abort("{.arg decay} must be one number in (0,1].")
    if (is.null(time_col) || !time_col %in% names(data))
      .acr_abort("method='weighted' needs a time column (time_col) for recency weights.")
    if (!is.numeric(data[[time_col]]) || anyNA(data[[time_col]]))
      .acr_abort("{.field {time_col}} must be numeric without NA for weighted conformal.")
  }
  if (nrow(cal) < 5L)
    .acr_abort("Only {nrow(cal)} calibration rows: conformal quantiles are meaningless below 5 and unreliable below {min_calibration}.")
  if (nrow(cal) < min_calibration)
    .acr_warn("Only {nrow(cal)} calibration rows (< min_calibration={min_calibration}): the conformal quantile is coarse and coverage is highly variable.")
  scores <- abs(cal$outcome - cal$prediction)
  times_cal <- if (method == "weighted") cal[[time_col]] else NULL
  times_tst <- if (method == "weighted") tst[[time_col]] else NULL

  conformal_q <- function(sc, w_cal = NULL, w_test = NULL) {
    n <- length(sc)
    if (method == "split") {
      k <- ceiling((n + 1) * (1 - alpha))
      if (k > n) return(list(q = Inf, status = "quantile_at_infinity_alpha_too_small_for_n"))
      list(q = sort(sc)[k], status = "ok")
    } else {
      # Weighted exchangeability: normalised weights over calibration scores
      # plus an atom at +Inf carrying the test point's weight.
      tot <- sum(w_cal) + w_test
      o <- order(sc)
      cw <- cumsum(w_cal[o]) / tot
      hit <- which(cw >= 1 - alpha)
      if (!length(hit))
        return(list(q = Inf, status = "quantile_at_infinity_weighted"))
      list(q = sc[o[hit[1]]], status = "ok")
    }
  }
  # Pooled quantile (per test row for weighted, since w_test varies).
  pooled_q <- function(i) {
    if (method == "split") return(conformal_q(scores))
    t_ref <- max(times_cal, times_tst[i])
    conformal_q(scores, decay^(t_ref - times_cal), decay^(t_ref - times_tst[i]))
  }
  group_levels <- sort(unique(c(groups_cal, groups_tst)))
  q_rows <- list(); fallback_groups <- character()
  group_q <- list()
  for (g in group_levels) {
    ii <- which(groups_cal == g)
    if (has_group && length(ii) >= min_calibration) {
      group_q[[g]] <- list(idx = ii, source = "group")
      q_rows[[g]] <- tibble::tibble(group = g, n_calibration = length(ii),
                                    source = "group",
                                    status = "group_quantile")
    } else {
      group_q[[g]] <- list(idx = seq_len(nrow(cal)), source = "pooled_fallback")
      if (has_group) fallback_groups <- c(fallback_groups, g)
      q_rows[[g]] <- tibble::tibble(
        group = g, n_calibration = length(ii), source = "pooled_fallback",
        status = if (has_group)
          sprintf("pooled_fallback_group_n_below_%d", min_calibration)
        else "pooled")
    }
  }
  if (length(fallback_groups))
    .acr_warn("Group(s) {paste(fallback_groups, collapse=', ')} have < {min_calibration} calibration rows: pooled quantile used and declared per row; per-group coverage for them is not guaranteed even marginally within group.")

  int_rows <- lapply(seq_len(nrow(tst)), function(i) {
    g <- groups_tst[i]; gi <- group_q[[g]]
    res <- if (method == "split") conformal_q(scores[gi$idx])
      else {
        t_ref <- max(times_cal[gi$idx], times_tst[i])
        conformal_q(scores[gi$idx], decay^(t_ref - times_cal[gi$idx]),
                    decay^(t_ref - times_tst[i]))
      }
    q <- res$q
    lo <- tst$prediction[i] - q; hi <- tst$prediction[i] + q
    if (outcome_type == "probability") { lo <- max(0, lo); hi <- min(1, hi) }
    tibble::tibble(row = i, group = g, prediction = tst$prediction[i],
                   lower = lo, upper = hi, half_width = q,
                   target_coverage = 1 - alpha,
                   quantile_source = gi$source,
                   outcome = if (is.numeric(tst$outcome)) tst$outcome[i] else NA_real_,
                   covered = if (is.numeric(tst$outcome) && is.finite(tst$outcome[i]))
                     tst$outcome[i] >= lo && tst$outcome[i] <= hi else NA,
                   status = res$status)
  })
  intervals <- tibble::as_tibble(do.call(rbind, int_rows))
  if (any(!is.finite(intervals$half_width)))
    .acr_warn("{sum(!is.finite(intervals$half_width))} interval(s) have infinite half-width: alpha={alpha} is too small for the calibration size/weights. The interval is honestly uninformative, not silently capped.")

  cov_rows <- list()
  eval_rows <- intervals[is.finite(intervals$outcome), , drop = FALSE]
  if (nrow(eval_rows)) {
    mk_cov <- function(z, label) {
      k <- sum(z$covered); n <- nrow(z)
      ci <- .acr_wilson(k, n, 0.95)
      tibble::tibble(group = label, n_test_evaluated = n, covered = k,
                     empirical_coverage = k / n,
                     lower = ci[1, "lower"], upper = ci[1, "upper"],
                     target_coverage = 1 - alpha,
                     mean_width = mean(z$upper - z$lower),
                     status = if (k / n < 1 - alpha - 0.05)
                       "below_target_by_more_than_5pp" else "ok")
    }
    cov_rows[[1]] <- mk_cov(eval_rows, "overall")
    if (has_group)
      for (g in sort(unique(eval_rows$group)))
        cov_rows[[length(cov_rows) + 1L]] <-
          mk_cov(eval_rows[eval_rows$group == g, , drop = FALSE], g)
  } else {
    cov_rows[[1]] <- tibble::tibble(
      group = "overall", n_test_evaluated = 0L, covered = NA_integer_,
      empirical_coverage = NA_real_, lower = NA_real_, upper = NA_real_,
      target_coverage = 1 - alpha,
      mean_width = mean(intervals$upper - intervals$lower),
      status = "no_test_outcomes_coverage_not_evaluable")
  }

  .acr_new_s3("acr_conformal",
    intervals = intervals,
    coverage = tibble::as_tibble(do.call(rbind, cov_rows)),
    quantiles = tibble::as_tibble(do.call(rbind, q_rows)),
    settings = list(alpha = alpha, method = method, decay = decay,
                    min_calibration = as.integer(min_calibration),
                    outcome_type = outcome_type, grouped = has_group),
    diagnostics = list(
      n_calibration = nrow(cal), n_test = nrow(tst),
      guarantee = "Marginal coverage >= 1-alpha under exchangeability of calibration and test cases (within group when group quantiles are used). Climate non-stationarity breaks exchangeability: past-calibrated intervals can undercover a shifted future; recency weighting assumes its declared weight model. Coverage here is a property of the procedure over repeated cases, not a probability for any single interval.",
      note = "Test outcomes, when supplied, are used only to evaluate coverage, never to build intervals."),
    provenance = .acr_provenance("climaterisk_conformal",
                                 .acr_hash(list(data$prediction, cal$outcome))))
}

#' @exportS3Method
print.acr_conformal <- function(x, ...) {
  .acr_compact_print(x, "acr_conformal", c(
    paste0("method: ", x$settings$method, "  target coverage: ",
           1 - x$settings$alpha, "  calibration n: ",
           x$diagnostics$n_calibration, "  test n: ", x$diagnostics$n_test),
    "guarantee: marginal under exchangeability; non-stationarity breaks it (see $diagnostics$guarantee)"))
  print(x$coverage, n = nrow(x$coverage)); invisible(x)
}
#' @exportS3Method
summary.acr_conformal <- function(object, ...) object$coverage
#' @exportS3Method
as.data.frame.acr_conformal <- function(x, row.names = NULL, optional = FALSE, ...)
  as.data.frame(x$intervals, row.names = row.names, optional = optional)
