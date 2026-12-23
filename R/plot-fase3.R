# Fase 3 plots: base graphics, Okabe-Ito, uncertainty labelled by kind,
# NA explicit, invisible auditable return. Posterior HDI is never drawn or
# labelled as a frequentist confidence interval.

#' @exportS3Method
plot.acr_bayes <- function(x, type = "forest", threshold = NULL, xlim = NULL,
                           main = NULL, ...) {
  .acr_no_dots(list(...))
  if (!identical(type, "forest"))
    .acr_abort("plot.acr_bayes type must be 'forest' (posterior forest with ROPE).")
  z <- x$summary
  thr <- if (is.null(threshold)) x$settings$threshold
    else .acr_check_threshold(threshold, prob = TRUE)
  xl <- .acr_prob_xlim(xlim)
  n <- nrow(z); y <- rev(seq_len(n))
  left <- min(24, max(9, max(nchar(z$stratum)) * 0.62))
  old <- .acr_plot_setup(mar = c(8.2, left, 3.6, 11)); on.exit(graphics::par(old), add = TRUE)
  graphics::plot(NA, xlim = xl$lim, ylim = c(0.4, n + 1.1), yaxt = "n",
                 xlab = "Event probability (posterior mean, HDI)",
                 ylab = "",
                 main = if (is.null(main)) "Bayesian stage risk (posterior HDI)" else main,
                 sub = "")
  graphics::mtext(sprintf("prior: %s | interval: posterior HDI %g (not a confidence interval)",
                          x$prior$used, x$settings$conf),
                  side = 3, line = 0.4, cex = 0.8, col = "grey25")
  graphics::axis(2, at = y, labels = z$stratum, las = 1, cex.axis = 0.78)
  graphics::abline(v = graphics::axTicks(1), col = "grey90", lty = 3)
  rope <- c(max(0, thr - x$settings$rope_delta),
            min(1, thr + x$settings$rope_delta))
  graphics::rect(rope[1], 0.4, rope[2], n + 1.1,
                 col = grDevices::adjustcolor("#E69F00", alpha.f = 0.22),
                 border = NA)
  graphics::abline(v = thr, col = "#D55E00", lty = 2, lwd = 1.6)
  # Label anchored inside the panel (centred label at thr = 0.2 was clipped
  # at the left edge in visual inspection).
  graphics::text(if (thr < 0.6) thr + 0.015 else thr - 0.015, n + 0.72,
                 sprintf("declared threshold = %g; ROPE shaded", thr),
                 adj = c(if (thr < 0.6) 0 else 1, 0), cex = 0.75,
                 col = "#D55E00")
  for (i in seq_len(n)) {
    graphics::segments(z$hdi_lower[i], y[i], z$hdi_upper[i], y[i],
                       col = .acr_oi[1], lwd = 2)
    graphics::segments(c(z$hdi_lower[i], z$hdi_upper[i]), y[i] - 0.14,
                       c(z$hdi_lower[i], z$hdi_upper[i]), y[i] + 0.14,
                       col = .acr_oi[1], lwd = 2)
    graphics::points(z$posterior_mean[i], y[i], pch = 16, col = .acr_oi[1],
                     cex = 1.25)
    graphics::points(z$raw_frequency[i], y[i] - 0.3, pch = 4,
                     col = "grey45", cex = 0.9)
    graphics::mtext(sprintf("%d/%d  P(p>thr)=%.2f", z$events[i], z$n[i],
                            z$prob_above_threshold[i]),
                    side = 4, line = 0.4, at = y[i], las = 1, cex = 0.75,
                    col = "grey25")
  }
  .acr_footnote(paste0(
    "Dot = posterior mean; bar = posterior HDI; x = raw frequency events/n. ",
    "Reading above/below only when the whole HDI is outside the ROPE. | ",
    xl$note))
  invisible(data.frame(stratum = z$stratum, estimate = z$posterior_mean,
                       lower = z$hdi_lower, upper = z$hdi_upper,
                       raw_frequency = z$raw_frequency, threshold = thr,
                       rope_lower = rope[1], rope_upper = rope[2],
                       interval_type = "posterior_hdi",
                       stringsAsFactors = FALSE))
}

#' @exportS3Method
plot.acr_extremes_trend <- function(x, type = "trend", main = NULL, ...) {
  .acr_no_dots(list(...))
  if (!identical(type, "trend"))
    .acr_abort("plot.acr_extremes_trend type must be 'trend'.")
  d <- x$data; par <- x$parameters$estimate
  sigma_trend <- x$settings$sigma_trend; centre <- x$settings$centre
  grid_cov <- seq(min(d$covariate), max(x$settings$horizon_covariates),
                  length.out = 60)
  mu_line <- par[1] + par[2] * (grid_cov - centre)
  T_ref <- stats::median(x$return_levels$return_period)
  rl_line <- vapply(grid_cov, function(cv) {
    pp <- .acr_gev_trend_params_at(par, cv - centre, sigma_trend)
    .acr_gev_rl_at(pp$mu, pp$sigma, pp$xi, T_ref)
  }, numeric(1))
  old <- .acr_plot_setup(); on.exit(graphics::par(old), add = TRUE)
  graphics::plot(d$covariate, d$block_maximum, pch = 16, col = .acr_oi[1],
                 xlim = range(grid_cov),
                 ylim = range(c(d$block_maximum, rl_line), finite = TRUE),
                 xlab = "Covariate", ylab = "Block maximum",
                 main = if (is.null(main))
                   "Non-stationary GEV: location trend and return level" else main,
                 sub = "")
  graphics::mtext(sprintf("LR test vs stationary p = %.3g | dashed: %g-block return level by covariate; shaded span: horizon trajectory",
                          x$lr_test$p_value, T_ref),
                  side = 3, line = 0.4, cex = 0.78, col = "grey25")
  graphics::rect(min(x$settings$horizon_covariates), graphics::par("usr")[3],
                 max(x$settings$horizon_covariates), graphics::par("usr")[4],
                 col = grDevices::adjustcolor("#E69F00", alpha.f = 0.15),
                 border = NA)
  graphics::points(d$covariate, d$block_maximum, pch = 16, col = .acr_oi[1])
  graphics::lines(grid_cov, mu_line, col = .acr_oi[3], lwd = 2)
  graphics::lines(grid_cov, rl_line, col = "#D55E00", lwd = 2, lty = 2)
  graphics::abline(v = x$settings$eval_covariate, col = "grey50", lty = 3)
  graphics::legend("topleft", legend = c("block maxima", "mu(covariate)",
                                         sprintf("RL%g(covariate)", T_ref),
                                         "eval covariate"),
                   col = c(.acr_oi[1], .acr_oi[3], "#D55E00", "grey50"),
                   pch = c(16, NA, NA, NA), lty = c(NA, 1, 2, 3),
                   bty = "n", cex = 0.8)
  .acr_footnote("Trend extrapolation over the horizon is an assumption; return level at a covariate is a conditional quantile, not a waiting time.")
  invisible(data.frame(covariate = grid_cov, mu = mu_line,
                       return_level = rl_line, return_period = T_ref))
}

#' @exportS3Method
plot.acr_pot <- function(x, type = c("stability", "return_level"),
                         main = NULL, ...) {
  .acr_no_dots(list(...))
  type <- .acr_match_arg(type, c("stability", "return_level"), "type")
  if (type == "return_level") {
    z <- x$return_levels
    old <- .acr_plot_setup(); on.exit(graphics::par(old), add = TRUE)
    graphics::plot(z$return_period_years, z$return_level, log = "x", pch = 16,
                   col = .acr_oi[1],
                   ylim = range(c(z$lower, z$upper, z$return_level),
                                finite = TRUE),
                   xlab = "Return period (years, log scale)",
                   ylab = "Return level",
                   main = if (is.null(main)) "POT/GPD return levels" else main,
                   sub = "")
    graphics::mtext(sprintf("threshold = %g (%s), %d declustered clusters, xi = %.3f; bars: bootstrap interval",
                            x$settings$threshold, x$settings$threshold_source,
                            x$diagnostics$n_clusters,
                            x$parameters$estimate[2]),
                    side = 3, line = 0.4, cex = 0.78, col = "grey25")
    ok <- is.finite(z$lower)
    if (any(ok)) graphics::segments(z$return_period_years[ok], z$lower[ok],
                                    z$return_period_years[ok], z$upper[ok],
                                    col = .acr_oi[1], lwd = 2)
    graphics::abline(h = x$settings$threshold, col = "grey50", lty = 3)
    .acr_footnote("Levels far beyond the record are GPD extrapolations; the interval is the result.")
    return(invisible(as.data.frame(z)))
  }
  z <- x$stability
  old <- graphics::par(mfrow = c(1, 2), mar = c(5.2, 4.6, 3.4, 1.6),
                       oma = c(3.2, 0, 0, 0),
                       mgp = c(2.6, 0.7, 0), tcl = -0.35, cex.axis = 0.9)
  on.exit(graphics::par(old), add = TRUE)
  graphics::plot(z$threshold, z$xi, pch = 16, col = .acr_oi[1],
                 xlab = "Threshold", ylab = "Shape xi",
                 main = if (is.null(main)) "Threshold stability: xi" else main)
  graphics::abline(h = 0, col = "grey70", lty = 3)
  graphics::abline(v = x$settings$threshold, col = "#D55E00", lty = 2)
  graphics::plot(z$threshold, z$sigma_star, pch = 17, col = .acr_oi[3],
                 xlab = "Threshold", ylab = "Modified scale sigma*",
                 main = "Threshold stability: sigma*")
  graphics::abline(v = x$settings$threshold, col = "#D55E00", lty = 2)
  # Footnote in outer margin: .acr_footnote() anchors at the current (second)
  # panel and overflowed the right edge in visual inspection.
  graphics::mtext(paste0("  xi and sigma* = sigma - xi*threshold should be ",
                         "roughly constant above a valid threshold; dashed ",
                         "line: chosen threshold."),
                  side = 1, line = 0.8, adj = 0, outer = TRUE, cex = 0.72,
                  col = "grey25")
  graphics::mtext("  Drift is threshold sensitivity.",
                  side = 1, line = 1.65, adj = 0, outer = TRUE, cex = 0.72,
                  col = "grey25")
  invisible(as.data.frame(z))
}

#' @exportS3Method
plot.acr_dependence <- function(x, type = c("pseudo", "joint"),
                                main = NULL, ...) {
  .acr_no_dots(list(...))
  type <- .acr_match_arg(type, c("pseudo", "joint"), "type")
  if (type == "joint") {
    z <- x$joint
    old <- .acr_plot_setup(mar = c(8.6, 4.6, 3.6, 2.2))
    on.exit(graphics::par(old), add = TRUE)
    graphics::plot(seq_len(nrow(z)), z$estimate, pch = c(16, 17, 15),
                   col = .acr_oi[1:3], xaxt = "n", xlim = c(0.6, 3.4),
                   ylim = c(0, max(z$upper, z$estimate, na.rm = TRUE) * 1.15),
                   xlab = "", ylab = "Joint exceedance probability",
                   main = if (is.null(main)) "Compound joint exceedance" else main,
                   sub = "")
    graphics::axis(1, at = 1:3,
                   labels = c("selected copula", "empirical", "independence"),
                   cex.axis = 0.85)
    graphics::mtext(sprintf("selected family (AIC): %s | q = %g/%g",
                            x$settings$selected_family,
                            x$settings$quantile[1], x$settings$quantile[2]),
                    side = 3, line = 0.4, cex = 0.8, col = "grey25")
    ok <- is.finite(z$lower)
    graphics::segments(which(ok), z$lower[ok], which(ok), z$upper[ok],
                       col = .acr_oi[1:3][ok], lwd = 2)
    .acr_footnote("Copula interval: paired bootstrap with family re-selection. Independence is the reference, not a model.")
    return(invisible(as.data.frame(z)))
  }
  z <- x$pseudo; q <- x$settings$quantile
  old <- .acr_plot_setup(); on.exit(graphics::par(old), add = TRUE)
  graphics::plot(z$u, z$v, pch = 16, col = grDevices::adjustcolor(.acr_oi[1], 0.55),
                 xlim = c(0, 1), ylim = c(0, 1),
                 xlab = sprintf("Pseudo-observations: %s", x$settings$labels[1]),
                 ylab = sprintf("Pseudo-observations: %s", x$settings$labels[2]),
                 main = if (is.null(main)) "Compound dependence (pseudo-observations)" else main,
                 sub = "")
  graphics::rect(q[1], q[2], 1, 1,
                 col = grDevices::adjustcolor("#D55E00", alpha.f = 0.18),
                 border = "#D55E00", lty = 2)
  graphics::points(z$u, z$v, pch = 16,
                   col = grDevices::adjustcolor(.acr_oi[1], 0.55))
  graphics::mtext(sprintf("shaded: joint exceedance region q > %g/%g | tau = %.3f",
                          q[1], q[2], x$diagnostics$tau_empirical),
                  side = 3, line = 0.4, cex = 0.8, col = "grey25")
  .acr_footnote("Points in the shaded corner are empirical joint exceedances; tail clustering there is what lambda_U summarises.")
  invisible(as.data.frame(z))
}

#' @exportS3Method
plot.acr_conformal <- function(x, type = "coverage", main = NULL, ...) {
  .acr_no_dots(list(...))
  if (!identical(type, "coverage"))
    .acr_abort("plot.acr_conformal type must be 'coverage'.")
  z <- x$coverage
  old <- .acr_plot_setup(mar = c(8.6, 4.6, 3.6, 2.2))
  on.exit(graphics::par(old), add = TRUE)
  graphics::plot(seq_len(nrow(z)), z$empirical_coverage, pch = 16,
                 col = .acr_oi[1], xaxt = "n", ylim = c(0, 1),
                 xlim = c(0.6, nrow(z) + 0.4),
                 xlab = "", ylab = "Empirical coverage",
                 main = if (is.null(main))
                   "Conformal coverage by group" else main, sub = "")
  graphics::axis(1, at = seq_len(nrow(z)),
                 labels = paste0(z$group, "\nn=", z$n_test_evaluated),
                 cex.axis = 0.85)
  graphics::mtext(sprintf("method: %s | bars: Wilson interval for coverage",
                          x$settings$method),
                  side = 3, line = 0.4, cex = 0.8, col = "grey25")
  graphics::abline(h = 1 - x$settings$alpha, col = "#D55E00", lty = 2, lwd = 1.6)
  .acr_threshold_label(0.65, 1 - x$settings$alpha + 0.02, c(0.6, nrow(z) + 0.4),
                       sprintf("target = %g", 1 - x$settings$alpha))
  ok <- is.finite(z$lower)
  if (any(ok)) graphics::segments(which(ok), z$lower[ok], which(ok),
                                  z$upper[ok], col = .acr_oi[1], lwd = 2)
  na_rows <- which(!is.finite(z$empirical_coverage))
  if (length(na_rows)) {
    graphics::points(na_rows, rep(0.04, length(na_rows)), pch = 4,
                     col = "grey40", cex = 1.2)
    graphics::text(na_rows, rep(0.10, length(na_rows)), "NA (not zero)",
                   cex = 0.78, col = "grey40")
  }
  .acr_footnote("Guarantee is marginal under exchangeability; climate non-stationarity breaks it. Per-group coverage exposes conditional failure.")
  invisible(as.data.frame(z))
}

#' @exportS3Method
plot.acr_partition <- function(x, type = "fractions", main = NULL, ...) {
  .acr_no_dots(list(...))
  if (!identical(type, "fractions"))
    .acr_abort("plot.acr_partition type must be 'fractions'.")
  z <- x$components
  periods <- unique(z$period); comps <- unique(z$component)
  old <- .acr_plot_setup(); on.exit(graphics::par(old), add = TRUE)
  fr <- z$fraction[is.finite(z$fraction)]
  graphics::plot(NA, xlim = c(1, length(periods)),
                 ylim = range(c(0, 1, fr), finite = TRUE), xaxt = "n",
                 xlab = "Period", ylab = "Fraction of ensemble variance",
                 main = if (is.null(main))
                   "Hawkins-Sutton variance partition" else main, sub = "")
  graphics::axis(1, at = seq_along(periods), labels = periods, cex.axis = 0.9)
  graphics::mtext("negative fractions are estimator noise, shown not truncated",
                  side = 3, line = 0.4, cex = 0.8, col = "grey25")
  graphics::abline(h = c(0, 1), col = "grey70", lty = 3)
  for (j in seq_along(comps)) {
    zz <- z[z$component == comps[j], ]
    zz <- zz[match(periods, zz$period), ]
    graphics::lines(seq_along(periods), zz$fraction,
                    col = .acr_oi[(j - 1) %% length(.acr_oi) + 1],
                    lty = .acr_lty[(j - 1) %% length(.acr_lty) + 1], lwd = 2)
    graphics::points(seq_along(periods), zz$fraction,
                     col = .acr_oi[(j - 1) %% length(.acr_oi) + 1],
                     pch = .acr_pch[(j - 1) %% length(.acr_pch) + 1])
  }
  graphics::legend("topleft", legend = comps, col = .acr_oi[seq_along(comps)],
                   pch = .acr_pch[seq_along(comps)],
                   lty = .acr_lty[seq_along(comps)], bty = "n", cex = 0.8)
  .acr_footnote("Fractions are shares of ensemble spread, not probabilities or causal attribution.")
  invisible(as.data.frame(z))
}

#' @exportS3Method
plot.acr_storylines <- function(x, type = "strip", main = NULL, ...) {
  .acr_no_dots(list(...))
  if (!identical(type, "strip"))
    .acr_abort("plot.acr_storylines type must be 'strip'.")
  z <- x$summary
  label <- paste(z$storyline, z$period, sep = " / ")
  n <- nrow(z); y <- rev(seq_len(n))
  old <- .acr_plot_setup(mar = c(8.2, min(24, max(9, max(nchar(label)) * 0.62)),
                                 3.6, 9))
  on.exit(graphics::par(old), add = TRUE)
  graphics::plot(NA, xlim = range(c(z$dispersion_lower, z$dispersion_upper),
                                  finite = TRUE),
                 ylim = c(0.4, n + 0.9), yaxt = "n",
                 xlab = "Value (conditional on storyline)",
                 ylab = "",
                 main = if (is.null(main))
                   "Storylines: conditional summaries, no probability" else main,
                 sub = "")
  graphics::mtext("bar: within-storyline dispersion quantiles (not a confidence interval)",
                  side = 3, line = 0.4, cex = 0.8, col = "grey25")
  graphics::axis(2, at = y, labels = label, las = 1, cex.axis = 0.8)
  for (i in seq_len(n)) {
    col <- .acr_oi[(i - 1) %% length(.acr_oi) + 1]
    graphics::segments(z$dispersion_lower[i], y[i], z$dispersion_upper[i],
                       y[i], col = col, lwd = 2)
    graphics::points(z$median[i], y[i], pch = .acr_pch[(i - 1) %% 8 + 1],
                     col = col, cex = 1.25)
    graphics::mtext(sprintf("n=%d, P=NA", z$n_members[i]), side = 4,
                    line = 0.4, at = y[i], las = 1, cex = 0.75, col = "grey25")
  }
  .acr_footnote("No probability is attributed to any storyline; do not average storylines into a probabilistic estimate.")
  invisible(data.frame(label = label, median = z$median,
                       lower = z$dispersion_lower, upper = z$dispersion_upper,
                       mode = "storyline_conditional_no_probability"))
}

#' @exportS3Method
plot.acr_bias_adjust <- function(x, type = "signal", main = NULL, ...) {
  .acr_no_dots(list(...))
  if (!identical(type, "signal"))
    .acr_abort("plot.acr_bias_adjust type must be 'signal'.")
  z <- x$signal
  old <- .acr_plot_setup(mar = c(8.6, 4.6, 3.6, 2.2))
  on.exit(graphics::par(old), add = TRUE)
  # x dodged so before/after points stay visible when QDM preserves the
  # signal exactly (they coincided in visual inspection).
  graphics::plot(seq_len(nrow(z)) - 0.09, z$signal_before_adjustment, pch = 16,
                 col = .acr_oi[1], xaxt = "n",
                 xlim = c(0.7, nrow(z) + 0.3),
                 ylim = range(c(z$signal_before_adjustment,
                                z$signal_after_adjustment, 0), finite = TRUE),
                 xlab = "", ylab = "Climate-change signal (future - historical)",
                 main = if (is.null(main))
                   "Bias adjustment: signal before vs after" else main, sub = "")
  graphics::axis(1, at = seq_len(nrow(z)), labels = z$quantity, cex.axis = 0.85)
  graphics::mtext(sprintf("method: %s | trend preservation: %s",
                          x$settings$method,
                          if (!is.null(x$settings$trend_preservation))
                            x$settings$trend_preservation
                          else x$settings$trend_preserving),
                  side = 3, line = 0.4, cex = 0.8, col = "grey25")
  graphics::abline(h = 0, col = "grey70", lty = 3)
  graphics::points(seq_len(nrow(z)) + 0.09, z$signal_after_adjustment, pch = 17,
                   col = "#D55E00", cex = 1.2)
  graphics::segments(seq_len(nrow(z)) - 0.09, z$signal_before_adjustment,
                     seq_len(nrow(z)) + 0.09, z$signal_after_adjustment,
                     col = "grey60", lty = 2)
  graphics::legend("topleft",
                   legend = c("model signal before", "signal after adjustment"),
                   col = c(.acr_oi[1], "#D55E00"), pch = c(16, 17),
                   bty = "n", cex = 0.8)
  .acr_footnote("Vertical gap = signal distortion. Univariate adjustment does not preserve spells or compound dependence.")
  invisible(as.data.frame(z))
}
