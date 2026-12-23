# Plot layer (Fase 2): base graphics only, no new dependency.
# Rules enforced here: colourblind-safe Okabe-Ito palette with symbol/line
# redundancy (colour never alone); probability axes fixed to [0, 1] unless
# the user explicitly zooms (annotated in the footnote); delta axes
# symmetric around zero; NA drawn explicitly (grey x + "NA" label, never
# as zero); uncertainty always drawn and labelled by kind (confidence
# interval vs between-member dispersion vs sensitivity dispersion/bounds);
# declared thresholds drawn when supplied/stored; par() restored; the
# plotted data are returned invisibly for audit/testing without snapshots.

.acr_oi <- c("#0072B2", "#E69F00", "#009E73", "#CC79A7", "#56B4E9",
             "#D55E00", "#000000", "#F0E442")
.acr_pch <- c(16, 17, 15, 18, 8, 4, 3, 7)
.acr_lty <- c(1, 2, 4, 5, 3, 6, 1, 2)

.acr_short_label <- function(z, cols) {
  cols <- intersect(cols, names(z))
  cols <- cols[vapply(cols, function(nm) any(!is.na(z[[nm]])), logical(1))]
  # drop constant columns (site/hazard already in title) to keep labels legible
  vary <- cols[vapply(cols, function(nm) length(unique(stats::na.omit(z[[nm]]))) > 1L, logical(1))]
  if (length(vary)) cols <- vary
  if (!length(cols)) return(rep("all", nrow(z)))
  parts <- lapply(cols, function(nm) { v <- as.character(z[[nm]]); v[is.na(v)] <- "NA"; v })
  do.call(paste, c(parts, sep = " / "))
}
.acr_plot_setup <- function(mar = c(7.6, 4.6, 3.2, 2.2)) {
  old <- graphics::par(mar = mar, mgp = c(2.6, 0.7, 0), tcl = -0.35,
                       cex.axis = 0.9, cex.lab = 1.0)
  old
}
.acr_footnote <- function(txt) {
  # Wrap to the width actually available from the panel's left edge to the
  # device edge, so long footnotes take fewer lines and are not cut.
  avail <- graphics::par("din")[1] - graphics::par("mai")[2] - 0.15
  lines <- strwrap(txt, width = max(45L, as.integer(11.5 * avail)))
  for (i in seq_along(lines))
    graphics::mtext(lines[i], side = 1, line = 3.9 + (i - 1) * 0.85, adj = 0,
                    cex = 0.72, col = "grey25")
}
# Threshold label inside the panel (never over the subtitle), shifted away
# from the axis edges so it is not clipped.
.acr_threshold_label <- function(x, y, lim, txt) {
  frac <- (x - lim[1]) / diff(lim)
  adj <- if (frac < 0.18) 0 else if (frac > 0.82) 1 else 0.5
  graphics::text(x, y, txt, adj = c(adj, 0), cex = 0.75, col = "#D55E00")
}
.acr_check_threshold <- function(threshold, prob = TRUE) {
  if (is.null(threshold)) return(NULL)
  if (!is.numeric(threshold) || length(threshold) != 1L || !is.finite(threshold))
    .acr_abort("{.arg threshold} must be NULL or one finite number.")
  if (prob && (threshold < 0 || threshold > 1))
    .acr_abort("{.arg threshold} for a probability axis must lie in [0, 1].")
  as.numeric(threshold)
}
.acr_prob_xlim <- function(xlim) {
  if (is.null(xlim)) return(list(lim = c(0, 1), note = "probability scale fixed [0,1]"))
  if (!is.numeric(xlim) || length(xlim) != 2L || any(!is.finite(xlim)) || xlim[1] >= xlim[2])
    .acr_abort("{.arg xlim} must be two increasing finite numbers.")
  list(lim = xlim, note = sprintf("ZOOMED probability scale [%g,%g] (user-declared; not [0,1])",
                                  xlim[1], xlim[2]))
}
# Forest of estimates with intervals; rows top-to-bottom as supplied.
.acr_forest <- function(label, estimate, lower, upper, xlab, main, sub,
                        footnote, threshold = NULL, xlim = NULL,
                        right_label = NULL, sens_lower = NULL, sens_upper = NULL,
                        group = NULL) {
  n <- length(estimate)
  if (!n) .acr_abort("Nothing to plot: zero rows.")
  xl <- .acr_prob_xlim(xlim)
  left <- min(22, max(8, max(nchar(label)) * 0.62))
  right <- if (is.null(right_label)) 2.2 else min(12, max(5, max(nchar(right_label)) * 0.55))
  old <- .acr_plot_setup(mar = c(7.6, left, 3.4, right)); on.exit(graphics::par(old), add = TRUE)
  y <- rev(seq_len(n))
  graphics::plot(NA, xlim = xl$lim, ylim = c(0.4, n + 1.0), yaxt = "n",
                 xlab = xlab, ylab = "", main = main, sub = "")
  graphics::mtext(sub, side = 3, line = 0.4, cex = 0.8, col = "grey25")
  graphics::axis(2, at = y, labels = label, las = 1, cex.axis = 0.78)
  graphics::abline(v = graphics::axTicks(1), col = "grey90", lty = 3)
  if (!is.null(threshold)) {
    graphics::abline(v = threshold, col = "#D55E00", lty = 2, lwd = 1.6)
    .acr_threshold_label(threshold, n + 0.62, xl$lim,
                         sprintf("declared threshold = %g", threshold))
  }
  grp_levels <- if (is.null(group)) "all" else unique(group)
  for (i in seq_len(n)) {
    gi <- if (is.null(group)) 1L else match(group[i], grp_levels)
    col <- .acr_oi[(gi - 1L) %% length(.acr_oi) + 1L]
    pch <- .acr_pch[(gi - 1L) %% length(.acr_pch) + 1L]
    if (!is.null(sens_lower) && is.finite(sens_lower[i]) && is.finite(sens_upper[i]) &&
        sens_upper[i] > sens_lower[i])
      graphics::segments(sens_lower[i], y[i] - 0.22, sens_upper[i], y[i] - 0.22,
                         col = "grey60", lwd = 3, lend = 1)
    if (!is.finite(estimate[i])) {
      graphics::points(xl$lim[1] + 0.015 * diff(xl$lim), y[i], pch = 4,
                       col = "grey40", cex = 1.2, lwd = 1.6)
      graphics::text(xl$lim[1] + 0.04 * diff(xl$lim), y[i], "NA (not zero)",
                     adj = 0, cex = 0.78, col = "grey40")
    } else {
      if (is.finite(lower[i]) && is.finite(upper[i])) {
        graphics::segments(lower[i], y[i], upper[i], y[i], col = col, lwd = 2)
        graphics::segments(c(lower[i], upper[i]), y[i] - 0.14,
                           c(lower[i], upper[i]), y[i] + 0.14, col = col, lwd = 2)
      } else {
        graphics::text(estimate[i], y[i] + 0.3, "no interval", cex = 0.68, col = "grey40")
      }
      graphics::points(estimate[i], y[i], pch = pch, col = col, cex = 1.25)
    }
    if (!is.null(right_label))
      graphics::mtext(right_label[i], side = 4, line = 0.4, at = y[i],
                      las = 1, cex = 0.75, col = "grey25")
  }
  # group is named in each row label; colour+symbol are redundant encodings
  .acr_footnote(paste0(footnote, " | ", xl$note))
  invisible(data.frame(label = label, estimate = estimate, lower = lower,
                       upper = upper, threshold = if (is.null(threshold)) NA_real_ else threshold,
                       stringsAsFactors = FALSE))
}

# Stage x year heatmap of event occurrence. Cell = share of the valid
# exposures in that stage/year with at least one event (0/1 when there is a
# single valid exposure, the usual stage-aligned design). A cell with no
# valid exposure is explicit NA (grey, labelled), never zero. The colour
# scale is fixed to [0, 1] and declared; it is never rescaled to the data
# range. Pooling several valid exposures into one cell is warned and the
# per-cell denominators are returned.
.acr_heatmap_stage_year <- function(exposure, events, hazard_id, main = NULL,
                                    stage_order = NULL) {
  if (is.null(exposure) || !is.data.frame(exposure) || !nrow(exposure))
    .acr_abort("Heatmap needs stored exposures (stage x year); this object has none. No cell is fabricated.")
  need <- c("year", "stage_id", "valid_exposure")
  miss <- setdiff(need, names(exposure))
  if (length(miss))
    .acr_abort("Heatmap needs exposure columns {paste(miss, collapse=', ')} (stage-aligned exposures); this object does not store them.")
  if (all(is.na(exposure$stage_id)))
    .acr_abort("Heatmap is stage x year, but these exposures have no stage_id (not stage-aligned). Use type='forest'/'trajectory' or recompute with stages.")
  ex <- exposure[!is.na(exposure$stage_id) & !is.na(exposure$year), , drop = FALSE]
  if (!nrow(ex)) .acr_abort("No stage-aligned exposures with a year to draw as a heatmap.")
  # Flag exposures with >= 1 event, matching on every shared key so sites /
  # sowing dates are never cross-matched.
  ex$.event <- FALSE
  if (!is.null(events) && is.data.frame(events) && nrow(events)) {
    keys <- intersect(c(".site_id", "sowing_id", "year", "stage_id"), names(events))
    keys <- intersect(keys, names(ex))
    if (!all(c("year", "stage_id") %in% keys))
      .acr_abort("Stored events lack year/stage_id, so they cannot be matched to stage x year exposures.")
    ex$.event <- .acr_group_key(ex, keys) %in% .acr_group_key(events, keys)
  }
  stages <- if (!is.null(stage_order)) {
    c(intersect(stage_order, unique(ex$stage_id)),
      setdiff(unique(ex$stage_id), stage_order))
  } else unique(ex$stage_id)
  years <- sort(unique(ex$year))
  cells <- do.call(rbind, lapply(stages, function(st) {
    do.call(rbind, lapply(years, function(yr) {
      z <- ex[ex$stage_id == st & ex$year == yr, , drop = FALSE]
      valid <- z$valid_exposure %in% TRUE
      n_valid <- sum(valid); n_event <- sum(valid & z$.event)
      data.frame(stage_id = st, year = yr,
                 value = if (n_valid > 0L) n_event / n_valid else NA_real_,
                 n_valid = n_valid, n_event_exposures = n_event,
                 n_invalid = sum(!valid),
                 status = if (!nrow(z)) "no_exposure_row"
                          else if (n_valid == 0L) "no_valid_exposure_na"
                          else "ok",
                 stringsAsFactors = FALSE)
    }))
  }))
  pooled <- cells$n_valid > 1L
  if (any(pooled))
    .acr_warn("Heatmap pools {sum(pooled)} stage x year cell(s) with >1 valid exposure (sites/sowing dates): the cell value is the share of valid exposures with an event and n_valid is returned per cell. Subset the object for a single site/sowing design if pooling is not intended.")
  ns <- length(stages); ny <- length(years)
  left <- min(20, max(8, max(nchar(stages)) * 0.62))
  old <- .acr_plot_setup(mar = c(7.6, left, 3.4, 2.2)); on.exit(graphics::par(old), add = TRUE)
  # xlim reserves room for the colour scale so its labels are never clipped.
  graphics::plot(NA, xlim = c(0.5, ny + 2.6), ylim = c(0.5, ns + 0.5),
                 xaxt = "n", yaxt = "n", xlab = "year", ylab = "",
                 main = if (is.null(main)) paste0("Event occurrence by stage and year: ", hazard_id) else main)
  step <- max(1L, ceiling(ny / 15))
  tick <- seq(1L, ny, by = step)
  graphics::axis(1, at = tick, labels = years[tick], las = 2, cex.axis = 0.8)
  graphics::axis(2, at = rev(seq_len(ns)), labels = stages, las = 1, cex.axis = 0.85)
  pal <- grDevices::colorRampPalette(c("#F7FBFF", "#6BAED6", "#08306B"))(101L)
  for (i in seq_len(nrow(cells))) {
    xi <- match(cells$year[i], years); yi <- ns - match(cells$stage_id[i], stages) + 1L
    v <- cells$value[i]
    if (is.finite(v)) {
      graphics::rect(xi - 0.5, yi - 0.5, xi + 0.5, yi + 0.5,
                     col = pal[round(v * 100) + 1L], border = "white", lwd = 0.6)
      graphics::text(xi, yi, if (cells$n_valid[i] == 1L) sprintf("%d", v) else sprintf("%.2f", v),
                     cex = 0.62, col = if (v > 0.6) "white" else "grey25")
    } else {
      graphics::rect(xi - 0.5, yi - 0.5, xi + 0.5, yi + 0.5,
                     col = "grey88", border = "white", lwd = 0.6)
      graphics::text(xi, yi, "NA", cex = 0.58, col = "grey40")
    }
  }
  # Fixed [0,1] colour scale, drawn in the right margin.
  graphics::par(xpd = TRUE)
  bar_x <- ny + 0.95; bar_w <- 0.45
  for (k in 0:50)
    graphics::rect(bar_x, 0.5 + ns * k / 51, bar_x + bar_w, 0.5 + ns * (k + 1) / 51,
                   col = pal[round(k / 50 * 100) + 1L], border = NA)
  graphics::rect(bar_x, 0.5, bar_x + bar_w, ns + 0.5, border = "grey40")
  for (b in c(0, 0.25, 0.5, 0.75, 1))
    graphics::text(bar_x + bar_w + 0.12, 0.5 + ns * b, sprintf("%g", b),
                   adj = c(0, 0.5), cex = 0.72, col = "grey25")
  graphics::text(bar_x + bar_w / 2, ns + 0.95, "share", adj = c(0.5, 0), cex = 0.75)
  graphics::par(xpd = FALSE)
  .acr_footnote("cell = share of valid exposures in that stage/year with >=1 event (0/1 for a single valid exposure); grey NA = no valid exposure (not zero); colour scale fixed [0,1], not rescaled to the data")
  invisible(cells)
}

#' Plot agriClimateRisk results
#'
#' Base-graphics plots (no new dependency) that always draw the stored
#' uncertainty, labelled by kind: confidence/credible interval,
#' between-member dispersion (not a confidence interval), or sensitivity
#' dispersion/bounds. Probability axes are fixed to `[0, 1]` unless the
#' user zooms with `xlim`/`ylim` (annotated on the figure); delta axes are
#' symmetric around zero. `NA` estimates are drawn as a grey `x` labelled
#' `NA (not zero)`. Colour is the colourblind-safe Okabe-Ito palette and is
#' always redundant with symbol/line type. Each method invisibly returns
#' the plotted data for audit.
#'
#' @param x Result object.
#' @param type Plot type, per class (see Details in the Fase 2 report):
#'   `acr_risk`: `"forest"` or `"heatmap"` (stage x year event occurrence,
#'   fixed `[0, 1]` colour scale, `NA` cell = no valid exposure);
#'   `acr_completion`: `"forest"`; `acr_sowing`: `"curve"` or
#'   `"window"`; `acr_scenario`: `"ensemble"` (member strip of deltas) or
#'   `"fan"` (member trajectories over ordered sowing dates with dispersion
#'   band); `acr_uncertainty`: `"forest"`, `"strip"`, or `"decompose"`;
#'   `acr_event`: `"return_level"`, `"trajectory"`, or `"heatmap"`;
#'   `acr_compound`: `"forest"`; `acr_forecast`: `"reliability"` or
#'   `"roc"`; `acr_balance`: `"trajectory"`. A `threshold` supplied for a
#'   type that does not draw one errors instead of being ignored.
#' @param threshold Optional declared decision threshold drawn as a dashed
#'   line. Stored sowing constraints are used when `threshold` is `NULL`.
#' @param xlim,ylim Optional explicit axis limits (zoom is annotated).
#' @param main Optional title override.
#' @param ... Reserved; unknown arguments error.
#' @return Invisibly, a data frame with the plotted values.
#' @name plot.acr
#' @seealso [climaterisk_table()], [climaterisk_probability()]
#' @references
#'
#'   Okabe, M. and Ito, K. (2008). Color universal design (CUD):
#'   how to make figures and presentations that are friendly to
#'   colorblind people. (Palette used redundantly with symbol/line type.)
#'
#'   Wilson, E. B. (1927). Probable inference, the law of
#'   succession, and statistical inference. Journal of the American
#'   Statistical Association, 22(158), 209-212.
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
#' plot(r, threshold = 0.30)
NULL

#' @rdname plot.acr
#' @exportS3Method
plot.acr_risk <- function(x, type = "forest", threshold = NULL, xlim = NULL, main = NULL, ...) {
  if (length(list(...))) .acr_abort("Unknown arguments in ...: {paste(names(list(...)),collapse=', ')}.")
  if (!type %in% c("forest", "heatmap")) .acr_abort("plot.acr_risk type must be 'forest' or 'heatmap'.")
  if (identical(type, "heatmap")) {
    if (!is.null(threshold) || !is.null(xlim))
      .acr_abort("The stage x year heatmap has a fixed [0,1] colour scale and draws no threshold; {.arg threshold}/{.arg xlim} are not used here (use type='forest' for a declared threshold).")
    ev <- x$source_event
    if (is.null(ev) || !inherits(ev, "acr_event"))
      .acr_abort("Heatmap needs the stored source event object with stage x year exposures; this acr_risk does not carry one. Recompute via climaterisk_probability() on stage-aligned events, or use type='forest'.")
    return(.acr_heatmap_stage_year(ev$exposure, ev$events, ev$hazard@hazard_id,
                                   main = main,
                                   stage_order = unique(x$probability$stage_id)))
  }
  threshold <- .acr_check_threshold(threshold)
  z <- x$probability
  hz <- x$definitions$hazard
  unit <- if (!is.null(hz) && !is.null(hz@parameters$unit)) hz@parameters$unit else ""
  .acr_forest(
    label = .acr_short_label(z, c("stage_id", "sowing_key", ".site_id")),
    estimate = z$probability, lower = z$lower, upper = z$upper,
    xlab = "event probability per valid exposure",
    main = if (is.null(main)) paste0("Risk by phenological stage: ", z$hazard_id[1]) else main,
    sub = sprintf("hazard %s %s %g %s, duration %s; bars = %s interval (conf=%s)",
                  hz@variable, hz@direction, hz@threshold, unit, hz@duration,
                  z$interval_method[1], z$conf[1]),
    footnote = "grey thick tick below = sensitivity bounds over invalid exposures (probability_min/max); right = events/n (n_invalid)",
    threshold = threshold, xlim = xlim,
    right_label = paste0(z$events, "/", z$n, " (", .acr_col_or_na(z, "n_invalid"), " inv.)"),
    sens_lower = .acr_col_or_na(z, "probability_min"),
    sens_upper = .acr_col_or_na(z, "probability_max"),
    group = if ("stage_id" %in% names(z)) z$stage_id else NULL)
}

#' @rdname plot.acr
#' @exportS3Method
plot.acr_completion <- function(x, type = "forest", threshold = NULL, xlim = NULL, main = NULL, ...) {
  if (length(list(...))) .acr_abort("Unknown arguments in ...: {paste(names(list(...)),collapse=', ')}.")
  if (!identical(type, "forest")) .acr_abort("plot.acr_completion type must be 'forest'.")
  threshold <- .acr_check_threshold(threshold)
  z <- x$summary
  .acr_forest(.acr_short_label(z, c(".site_id", "sowing_key")),
    z$probability, z$lower, z$upper, "cycle-completion probability",
    if (is.null(main)) paste0("Completion: ", x$crop_id, " / ", x$cultivar) else main,
    sprintf("bars = %s interval (conf=%s)", z$interval_method[1], z$conf[1]),
    "right = completed/n", threshold, xlim,
    right_label = paste0(z$completed, "/", z$n))
}

#' @rdname plot.acr
#' @exportS3Method
plot.acr_sowing <- function(x, type = c("curve", "window"), threshold = NULL,
                            ylim = NULL, main = NULL, ...) {
  if (length(list(...))) .acr_abort("Unknown arguments in ...: {paste(names(list(...)),collapse=', ')}.")
  type <- .acr_match_arg(type, c("curve", "window"), "type")
  threshold <- .acr_check_threshold(threshold)
  if (type == "window") {
    z <- x$candidates[order(x$candidates$.site_id, x$candidates$sowing_key), , drop = FALSE]
    old <- .acr_plot_setup(); on.exit(graphics::par(old), add = TRUE)
    dates <- sort(unique(z$sowing_key)); xi <- match(z$sowing_key, dates)
    yl <- .acr_prob_xlim(ylim)
    graphics::plot(NA, xlim = c(0.6, length(dates) + 0.4), ylim = yl$lim, xaxt = "n",
                   xlab = "sowing date (MM-DD)", ylab = "completion probability",
                   main = if (is.null(main)) "Sowing window: completion, feasibility, Pareto" else main)
    graphics::axis(1, at = seq_along(dates), labels = dates, las = 2, cex.axis = 0.8)
    if (!is.null(threshold)) {
      graphics::abline(h = threshold, col = "#D55E00", lty = 2, lwd = 1.6)
      graphics::text(0.7, threshold + 0.03 * diff(yl$lim),
                     sprintf("declared threshold = %g", threshold),
                     adj = 0, cex = 0.75, col = "#D55E00")
    }
    for (i in seq_len(nrow(z))) {
      if (is.finite(z$completion_lower[i]))
        graphics::segments(xi[i], z$completion_lower[i], xi[i], z$completion_upper[i],
                           col = "grey55", lwd = 2)
      pch <- if (!isTRUE(z$evaluable[i])) 4 else if (isTRUE(z$pareto[i])) 18
             else if (isTRUE(z$is_feasible[i])) 16 else 1
      col <- if (!isTRUE(z$evaluable[i])) "grey40" else if (isTRUE(z$pareto[i])) "#009E73"
             else if (isTRUE(z$is_feasible[i])) "#0072B2" else "#D55E00"
      if (is.finite(z$completion_probability[i]))
        graphics::points(xi[i], z$completion_probability[i], pch = pch, col = col, cex = 1.4)
      else graphics::text(xi[i], 0.03, "NA", cex = 0.75, col = "grey40")
    }
    graphics::legend("bottomleft", c("Pareto (diamond)", "feasible (filled circle)",
                                     "infeasible (open circle)", "not evaluable (x)"),
                     pch = c(18, 16, 1, 4), col = c("#009E73", "#0072B2", "#D55E00", "grey40"),
                     cex = 0.75, bg = "white")
    .acr_footnote(paste0("bars = completion interval; feasibility/Pareto use point estimates (read with interval) | ", yl$note))
    return(invisible(as.data.frame(z)))
  }
  # curve: stage-specific risk over sowing dates when available
  series <- list()
  if (length(x$stage_risk)) {
    for (hid in names(x$stage_risk)) {
      z <- x$stage_risk[[hid]]$probability
      for (st in sort(unique(z$stage_id))) {
        zz <- z[z$stage_id == st, , drop = FALSE]
        zz <- zz[order(zz$sowing_key), , drop = FALSE]
        series[[paste(hid, st, sep = " / ")]] <- zz
      }
    }
  } else if (nrow(x$risk_matrix)) {
    for (hid in sort(unique(x$risk_matrix$hazard_id))) {
      zz <- x$risk_matrix[x$risk_matrix$hazard_id == hid, , drop = FALSE]
      series[[hid]] <- zz[order(zz$sowing_key), , drop = FALSE]
    }
  }
  if (!length(series)) .acr_abort("Sowing object has no stage_risk/risk_matrix rows to plot as a curve.")
  dates <- sort(unique(unlist(lapply(series, function(z) z$sowing_key))))
  if (is.null(threshold) && is.data.frame(x$constraints) && nrow(x$constraints)) {
    rc <- x$constraints[grepl("^risk_", x$constraints$metric), , drop = FALSE]
    if (nrow(rc) == 1L) threshold <- as.numeric(rc$value[1])
  }
  # Small multiples by hazard: bands of 10 series in one panel are illegible.
  hazards <- unique(sub(" / .*", "", names(series)))
  yl <- .acr_prob_xlim(ylim)
  old <- graphics::par(mfrow = c(length(hazards), 1), mar = c(3.2, 4.6, 2.6, 2.2),
                       oma = c(4.6, 1.2, 2.2, 0), mgp = c(2.6, 0.7, 0), tcl = -0.35)
  on.exit(graphics::par(old), add = TRUE)
  plotted <- list()
  for (h in hazards) {
    sn <- names(series)[sub(" / .*", "", names(series)) == h]
    graphics::plot(NA, xlim = c(1, length(dates) + 1.7), ylim = yl$lim, xaxt = "n",
                   xlab = "", ylab = "event probability",
                   main = paste0(h, if (length(sn) > 1L) " by phenological stage" else ""))
    graphics::axis(1, at = seq_along(dates), labels = dates, las = 2, cex.axis = 0.8)
    if (!is.null(threshold)) {
      graphics::abline(h = threshold, col = "#D55E00", lty = 2, lwd = 1.6)
      graphics::text(1, threshold + 0.03 * diff(yl$lim),
                     sprintf("declared threshold = %g", threshold),
                     adj = 0, cex = 0.75, col = "#D55E00")
    }
    for (j in seq_along(sn)) {
      z <- series[[sn[j]]]; xi <- match(z$sowing_key, dates)
      col <- .acr_oi[(j - 1L) %% length(.acr_oi) + 1L]
      ok <- is.finite(z$lower) & is.finite(z$upper)
      if (sum(ok) >= 2L)
        graphics::polygon(c(xi[ok], rev(xi[ok])), c(z$upper[ok], rev(z$lower[ok])),
                          col = grDevices::adjustcolor(col, alpha.f = 0.16), border = NA)
      graphics::lines(xi, z$probability, col = col, lty = .acr_lty[(j - 1L) %% 8L + 1L], lwd = 2)
      graphics::points(xi, z$probability, col = col, pch = .acr_pch[(j - 1L) %% 8L + 1L], cex = 1.15)
      na_i <- !is.finite(z$probability)
      if (any(na_i)) graphics::points(xi[na_i], rep(yl$lim[1] + 0.02 * diff(yl$lim), sum(na_i)),
                                      pch = 4, col = "grey40", cex = 1.2)
      plotted[[length(plotted) + 1L]] <- data.frame(
        series = sn[j], sowing_key = z$sowing_key, probability = z$probability,
        lower = z$lower, upper = z$upper, n = z$n, stringsAsFactors = FALSE)
    }
    graphics::legend("topright", legend = sub("^[^/]+/ ", "", sn),
                     col = .acr_oi[(seq_along(sn) - 1L) %% length(.acr_oi) + 1L],
                     pch = .acr_pch[(seq_along(sn) - 1L) %% length(.acr_pch) + 1L],
                     lty = .acr_lty[(seq_along(sn) - 1L) %% length(.acr_lty) + 1L],
                     cex = 0.72, bg = "white", title = "stage (colour+symbol+line)")
  }
  graphics::mtext(if (is.null(main)) "Risk by sowing date and phenological stage" else main,
                  side = 3, outer = TRUE, line = 0.6, font = 2, cex = 1.15)
  graphics::mtext("sowing date (MM-DD)", side = 1, outer = TRUE, line = 1.0)
  foot <- strwrap(paste0("band = Wilson interval per date x stage; x at bottom = NA (no valid exposure, not zero) | ", yl$note),
                  width = max(70L, as.integer(100 * graphics::par("pin")[1] / 5.5)))
  for (i in seq_along(foot))
    graphics::mtext(foot[i], side = 1, outer = TRUE, line = 2.1 + (i - 1) * 0.9,
                    adj = 0, cex = 0.72, col = "grey25")
  invisible(do.call(rbind, plotted))
}

#' @rdname plot.acr
#' @exportS3Method
plot.acr_scenario <- function(x, type = c("ensemble", "fan"), threshold = NULL,
                              main = NULL, ...) {
  if (length(list(...))) .acr_abort("Unknown arguments in ...: {paste(names(list(...)),collapse=', ')}.")
  type <- .acr_match_arg(type, c("ensemble", "fan"), "type")
  if (!is.null(threshold)) .acr_abort("Scenario deltas are read against zero change; {.arg threshold} is not used here (use climaterisk_table(threshold=) for a declared delta reference).")
  ch <- x$change
  if (!nrow(ch)) .acr_abort("Scenario object has no change rows to plot.")
  # Full stratum key (hazard_id included): short display labels must never
  # be the matching key, or homonymous metrics of different hazards merge.
  key_cols <- intersect(c(".site_id", "sowing_key", "stage_id", "hazard_id", "metric"), names(ch))
  if (type == "fan") {
    dates <- sort(unique(stats::na.omit(ch$sowing_key)))
    if (length(dates) < 3L)
      .acr_abort("Fan plot needs member trajectories over >= 3 ordered sowing dates (got {length(dates)}); use type='ensemble' for baseline-vs-future member dispersion. A fan is never fabricated from two periods.")
    old <- .acr_plot_setup(); on.exit(graphics::par(old), add = TRUE)
    graphics::plot(NA, xlim = c(1, length(dates)), ylim = c(0, 1), xaxt = "n",
                   xlab = "sowing date (MM-DD)", ylab = "future probability (per member)",
                   main = if (is.null(main)) "Ensemble fan: member trajectories + dispersion band" else main)
    graphics::axis(1, at = seq_along(dates), labels = dates, las = 2, cex.axis = 0.8)
    # dispersion band across members per date (all strata pooled only if one stratum)
    strat_cols <- setdiff(key_cols, "sowing_key")
    strata <- unique(.acr_group_key(ch, strat_cols))
    if (length(strata) > 1L)
      .acr_abort("Fan plot needs a single stratum (got {length(strata)}); subset the scenario or use type='ensemble'. Pooling strata into one fan would hide stage/hazard differences.")
    qs <- t(vapply(dates, function(d) {
      v <- ch$future_value[ch$sowing_key == d]; v <- v[is.finite(v)]
      if (!length(v)) return(c(NA, NA, NA, NA, NA))
      stats::quantile(v, c(0.1, 0.25, 0.5, 0.75, 0.9), names = FALSE)
    }, numeric(5)))
    xi <- seq_along(dates); ok <- is.finite(qs[, 3])
    graphics::polygon(c(xi[ok], rev(xi[ok])), c(qs[ok, 5], rev(qs[ok, 1])),
                      col = grDevices::adjustcolor("#56B4E9", 0.25), border = NA)
    graphics::polygon(c(xi[ok], rev(xi[ok])), c(qs[ok, 4], rev(qs[ok, 2])),
                      col = grDevices::adjustcolor("#0072B2", 0.30), border = NA)
    for (m in sort(unique(ch$label))) {
      z <- ch[ch$label == m, , drop = FALSE]; z <- z[order(z$sowing_key), , drop = FALSE]
      graphics::lines(match(z$sowing_key, dates), z$future_value, col = "grey45", lty = 3, lwd = 1)
      graphics::points(match(z$sowing_key, dates), z$future_value, col = "grey45", pch = 1, cex = 0.8)
    }
    graphics::lines(xi[ok], qs[ok, 3], col = "#0072B2", lwd = 2.5)
    graphics::points(xi[ok], qs[ok, 3], col = "#0072B2", pch = 16)
    # Baseline is subset to the plotted stratum by the full key; extra
    # baseline rows (other metrics/hazards/strata) are never drawn silently.
    base_all <- x$baseline
    base <- base_all[integer(0), , drop = FALSE]
    if (is.data.frame(base_all) && nrow(base_all)) {
      bcols <- intersect(strat_cols, names(base_all))
      keep <- .acr_group_key(base_all, bcols) == .acr_group_key(ch[1, , drop = FALSE], bcols)
      base <- base_all[keep, , drop = FALSE]
      base <- base[order(base$sowing_key), , drop = FALSE]
      if (sum(!keep) > 0L)
        .acr_warn("Fan plot: baseline subset to the plotted stratum; {sum(!keep)} baseline row(s) for other metric(s)/strata were not drawn. Subset baseline explicitly to silence this warning.")
      if (!nrow(base))
        .acr_warn("Fan plot: no baseline row matches the plotted stratum, so no baseline line is drawn.")
    }
    baseline_value <- if (nrow(base)) base$value[match(dates, base$sowing_key)] else rep(NA_real_, length(dates))
    if (nrow(base)) {
      graphics::lines(match(base$sowing_key, dates), base$value, col = "#D55E00", lty = 2, lwd = 2)
      graphics::points(match(base$sowing_key, dates), base$value, col = "#D55E00", pch = 17)
    }
    graphics::legend("bottomleft", c("member median", "IQR band (dispersion)", "10-90% band (dispersion)",
                                  "each member (grey dotted)", "baseline (dashed, triangle)"),
                     col = c("#0072B2", "#0072B2", "#56B4E9", "grey45", "#D55E00"),
                     pch = c(16, 15, 15, 1, 17), lty = c(1, NA, NA, 3, 2), cex = 0.72, bg = "white")
    .acr_footnote("bands = between-member dispersion quantiles, NOT confidence intervals | probability scale fixed [0,1]")
    return(invisible(data.frame(sowing_key = dates, q10 = qs[, 1], q25 = qs[, 2],
                                median = qs[, 3], q75 = qs[, 4], q90 = qs[, 5],
                                baseline_value = baseline_value)))
  }
  # ensemble strip of deltas
  ag <- x$ensemble_agreement
  ag_strat <- .acr_short_label(ag, c("metric", "hazard_id", "sowing_key", "stage_id", ".site_id"))
  ag_key <- .acr_group_key(ag, intersect(key_cols, names(ag)))
  ch_key <- .acr_group_key(ch, key_cols)
  base <- x$baseline
  bkey <- .acr_group_key(base, c(".site_id", "sowing_key", "stage_id", "hazard_id", "metric"))
  baseline_value <- base$value[match(.acr_group_key(ag, c(".site_id", "sowing_key", "stage_id", "hazard_id", "metric")), bkey)]
  n <- nrow(ag); y <- rev(seq_len(n))
  lim <- max(abs(c(ch$delta, ag$lower - baseline_value, ag$upper - baseline_value)), na.rm = TRUE)
  if (!is.finite(lim) || lim == 0) lim <- 0.1
  old <- .acr_plot_setup(mar = c(7.6, min(24, max(9, max(nchar(ag_strat)) * 0.62)), 3.4, 9)); on.exit(graphics::par(old), add = TRUE)
  graphics::plot(NA, xlim = c(-lim, lim), ylim = c(0.4, n + 0.9), yaxt = "n",
                 xlab = "delta future - baseline (probability; x100 = percentage points)",
                 ylab = "", main = if (is.null(main)) "Scenario ensemble: member deltas by stratum" else main)
  graphics::axis(2, at = y, labels = ag_strat, las = 1, cex.axis = 0.78)
  graphics::abline(v = 0, col = "#D55E00", lty = 2, lwd = 1.6)
  .acr_threshold_label(0, n + 0.62, c(-lim, lim), "zero change")
  for (i in seq_len(n)) {
    lo <- ag$lower[i] - baseline_value[i]; hi <- ag$upper[i] - baseline_value[i]
    if (is.finite(lo) && is.finite(hi))
      graphics::segments(lo, y[i], hi, y[i], col = "#0072B2", lwd = 3)
    members <- ch$delta[ch_key == ag_key[i]]
    jit <- seq(-0.18, 0.18, length.out = max(length(members), 1L))
    graphics::points(members, y[i] + jit[seq_along(members)], pch = 1, col = "grey30", cex = 1.1)
    if (is.finite(ag$median[i]))
      graphics::points(ag$median[i] - baseline_value[i], y[i], pch = 18, col = "#0072B2", cex = 1.5)
    graphics::mtext(sprintf("base=%.2f m=%d agr=%.2f", baseline_value[i],
                            ag$n_members[i], ag$direction_agreement[i]),
                    side = 4, line = 0.4, at = y[i], las = 1, cex = 0.72, col = "grey25")
  }
  .acr_footnote("blue bar = member-dispersion quantiles (NOT a confidence interval); circles = members; diamond = median | delta scale symmetric around 0")
  out <- data.frame(stratum = ag_strat, baseline = baseline_value,
                    median_delta = ag$median - baseline_value,
                    lower_delta = ag$lower - baseline_value,
                    upper_delta = ag$upper - baseline_value,
                    n_members = ag$n_members, stringsAsFactors = FALSE)
  for (nm in intersect(c(".site_id", "sowing_key", "stage_id", "hazard_id", "metric"), names(ag)))
    out[[nm]] <- ag[[nm]]
  attr(out, "members") <- data.frame(
    stratum = ag_strat[match(ch_key, ag_key)], delta = ch$delta,
    label = if ("label" %in% names(ch)) ch$label else NA_character_,
    stringsAsFactors = FALSE)
  for (nm in intersect(c(".site_id", "sowing_key", "stage_id", "hazard_id", "metric"), names(ch)))
    attr(out, "members")[[nm]] <- ch[[nm]]
  invisible(out)
}

#' @rdname plot.acr
#' @exportS3Method
plot.acr_uncertainty <- function(x, type = NULL, threshold = NULL, xlim = NULL,
                                 main = NULL, ...) {
  if (length(list(...))) .acr_abort("Unknown arguments in ...: {paste(names(list(...)),collapse=', ')}.")
  threshold <- .acr_check_threshold(threshold, prob = FALSE)
  z <- x$summary
  if (identical(x$method, "decompose")) {
    if (!is.null(type) && !identical(type, "decompose"))
      .acr_abort("Decompose uncertainty plots as type='decompose' only.")
    if (!is.null(threshold) || !is.null(xlim))
      .acr_abort("Decompose fractions are read against zero on a fixed [-1,1] scale; {.arg threshold}/{.arg xlim} are not used here.")
    est <- z$between_fraction_corrected; se <- z$between_fraction_jackknife_se
    n <- nrow(z); y <- rev(seq_len(n))
    label <- .acr_short_label(z, c("sowing_key", "stage_id", "hazard_id", "metric", "source"))
    # Full status, never truncated: shown directly when short, otherwise as
    # a code whose full text is spelled out in the footnote legend.
    right_full <- sprintf("g=%s %s", z$n_groups, z$status)
    status_note <- ""
    if (max(nchar(right_full)) <= 36L) {
      right <- right_full
    } else {
      ust <- unique(z$status)
      codes <- paste0("S", seq_along(ust))
      right <- sprintf("g=%s [%s]", z$n_groups, codes[match(z$status, ust)])
      status_note <- paste0(" Status codes (full, untruncated): ",
                            paste(sprintf("[%s] %s", codes, ust), collapse = "; "), ".")
    }
    left <- min(24, max(10, max(nchar(label)) * 0.55))
    right_mar <- min(26, max(9, max(nchar(right)) * 0.55))
    foot_txt <- paste0(
      "fractions not additive across sources; SE is a scale (Wald coverage < nominal at small g) | fixed scale [-1,1]",
      status_note)
    # Reserve enough bottom margin for every wrapped footnote line.
    est_lines <- ceiling(nchar(foot_txt) / 62) + 1L
    old <- .acr_plot_setup(mar = c(4.6 + est_lines * 0.9, left, 3.4, right_mar))
    on.exit(graphics::par(old), add = TRUE)
    # Fixed declared fraction scale [-1, 1]: a huge jackknife SE no longer
    # dictates the axis. Bars/estimates beyond the scale are clipped at the
    # edge with an arrow and declared in the footnote; exact values are in
    # the returned data and in climaterisk_table().
    graphics::plot(NA, xlim = c(-1, 1), ylim = c(0.4, n + 0.9), yaxt = "n",
               xlab = "between-fraction (df-corrected); bar = +/-1.96 jackknife SE",
               ylab = "", main = if (is.null(main)) "Variance decomposition by source" else main)
    graphics::axis(2, at = y, labels = label, las = 1, cex.axis = 0.74)
    graphics::abline(v = c(-0.5, 0.5), col = "grey90", lty = 3)
    graphics::abline(v = 0, col = "#D55E00", lty = 2, lwd = 1.6)
    .acr_threshold_label(0, n + 0.62, c(-1, 1), "zero (null reference)")
    if ("sowing_key" %in% names(z) && n > 1L) {
      brk <- which(z$sowing_key[-1] != z$sowing_key[-n])
      if (length(brk)) graphics::abline(h = n - brk + 0.5, col = "grey85", lty = 3)
    }
    clipped <- FALSE
    for (i in seq_len(n)) {
      if (!is.finite(est[i])) {
        graphics::points(-0.97, y[i], pch = 4, col = "grey40", cex = 1.1)
        graphics::text(-0.93, y[i], "NA", adj = 0, cex = 0.7, col = "grey40")
      } else {
        if (is.finite(se[i])) {
          lo <- est[i] - 1.96 * se[i]; hi <- est[i] + 1.96 * se[i]
          if (lo < -1 || hi > 1) clipped <- TRUE
          graphics::segments(max(lo, -1), y[i], min(hi, 1), y[i], col = "#0072B2", lwd = 2)
          if (lo < -1) graphics::arrows(-0.92, y[i], -1, y[i], length = 0.07, col = "#0072B2", lwd = 2)
          if (hi > 1) graphics::arrows(0.92, y[i], 1, y[i], length = 0.07, col = "#0072B2", lwd = 2)
        } else {
          graphics::text(min(max(est[i], -0.95), 0.75), y[i] + 0.32, "SE NA",
                         cex = 0.66, col = "grey40")
        }
        graphics::points(min(max(est[i], -1), 1), y[i], pch = 16, col = "#0072B2", cex = 1.2)
        if (est[i] < -1 || est[i] > 1) {
          clipped <- TRUE
          graphics::text(sign(est[i]) * 0.97, y[i] + 0.32, sprintf("%.2f", est[i]),
                         adj = if (est[i] > 0) 1 else 0, cex = 0.66, col = "#0072B2")
        }
      }
      graphics::mtext(right[i], side = 4, line = 0.4, at = y[i], las = 1,
                      cex = 0.7, col = "grey25")
    }
    .acr_footnote(paste0(foot_txt,
      if (clipped) " Arrow at edge = bar/estimate beyond [-1,1] (exact SE in returned data/table)." else ""))
    out <- data.frame(source = z$source, estimate = est, jackknife_se = se,
                      status = z$status, stringsAsFactors = FALSE)
    for (nm in intersect(c(".site_id", "sowing_key", "stage_id", "hazard_id", "metric"), names(z)))
      out[[nm]] <- z[[nm]]
    return(invisible(out))
  }
  if (is.null(type)) type <- if (identical(x$method, "bootstrap")) "forest" else "strip"
  if (!type %in% c("forest", "strip")) .acr_abort("plot.acr_uncertainty type must be 'forest' or 'strip'.")
  kind_label <- switch(x$method,
    bootstrap = "Wilson confidence interval on original counts (percentile = diagnostic only)",
    ensemble = "between-member dispersion quantiles (NOT a confidence interval)",
    monte_carlo = "parameter-sensitivity dispersion quantiles (NOT a confidence interval)",
    "interval")
  label <- .acr_short_label(z, c("stage_id", "hazard_id", "sowing_key", "metric", ".site_id"))
  est <- if ("estimate" %in% names(z)) z$estimate else z$mean
  # Probability scale is decided from the stored values; a declared
  # threshold outside [0, 1] on that scale errors (never silently dropped).
  vals <- c(est, z$lower, z$upper)
  if (type == "strip" && !is.null(x$draws) && nrow(x$draws)) vals <- c(vals, x$draws$value)
  vals <- vals[is.finite(vals)]
  prob_scale <- length(vals) > 0L && all(vals >= -0.001 & vals <= 1.001)
  threshold <- .acr_check_threshold(threshold, prob = prob_scale)
  if (type == "forest") {
    if (!prob_scale && is.null(xlim))
      xlim <- range(c(z$lower, z$upper, est, threshold), na.rm = TRUE)
    if (!is.null(threshold) && !is.null(xlim) &&
        (threshold < xlim[1] || threshold > xlim[2]))
      .acr_warn("Declared threshold {threshold} lies outside the plotted xlim and will not be visible; widen {.arg xlim} to draw it.")
    return(.acr_forest(label, est, z$lower, z$upper,
      paste0(x$method, " estimate"), if (is.null(main)) paste0("Uncertainty (", x$method, ")") else main,
      paste0("bars = ", kind_label), "right = n and MC-SE (finite-draw/member error)",
      threshold = threshold, xlim = xlim,
      right_label = sprintf("n=%s mc_se=%s", if ("n_cases" %in% names(z)) z$n_cases
                            else if ("n_members" %in% names(z)) z$n_members else z$n_draws,
                            format(z$mc_se, digits = 3))))
  }
  # strip of draws/members, matched to summary rows by the full stratum key
  d <- x$draws
  if (is.null(d) || !nrow(d)) .acr_abort("No draws stored for a strip plot; use type='forest'.")
  d_label <- .acr_short_label(d, c("stage_id", "hazard_id", "sowing_key", "metric", ".site_id"))
  key_cols <- intersect(c(".site_id", "sowing_key", "stage_id", "hazard_id", "metric"),
                        intersect(names(z), names(d)))
  z_key <- .acr_group_key(z, key_cols); d_key <- .acr_group_key(d, key_cols)
  strata_key <- unique(d_key)
  strata <- d_label[match(strata_key, d_key)]
  n <- length(strata); y <- rev(seq_len(n))
  dvals <- d$value[is.finite(d$value)]
  lim <- if (!is.null(xlim)) xlim
         else if (prob_scale) c(0, 1)
         else range(c(dvals, threshold), na.rm = TRUE)
  if (!is.null(threshold) && (threshold < lim[1] || threshold > lim[2]))
    .acr_warn("Declared threshold {threshold} lies outside the plotted xlim and will not be visible; widen {.arg xlim} to draw it.")
  old <- .acr_plot_setup(mar = c(7.6, min(24, max(9, max(nchar(strata)) * 0.62)), 3.4, 9)); on.exit(graphics::par(old), add = TRUE)
  graphics::plot(NA, xlim = lim, ylim = c(0.4, n + 1.0), yaxt = "n",
                 xlab = paste0(x$method, " value"), ylab = "",
                 main = if (is.null(main)) paste0("Uncertainty draws (", x$method, ")") else main)
  graphics::axis(2, at = y, labels = strata, las = 1, cex.axis = 0.78)
  if (!is.null(threshold)) {
    graphics::abline(v = threshold, col = "#D55E00", lty = 2, lwd = 1.6)
    .acr_threshold_label(threshold, n + 0.62, lim,
                         sprintf("declared threshold = %g", threshold))
  }
  for (i in seq_len(n)) {
    v <- d$value[d_key == strata_key[i]]
    jit <- rep(seq(-0.22, 0.22, length.out = 9), length.out = length(v))
    graphics::points(v, y[i] + jit, pch = 1, col = grDevices::adjustcolor("grey30", 0.55), cex = 0.85)
    srow <- match(strata_key[i], z_key)
    if (!is.na(srow) && is.finite(z$lower[srow])) {
      graphics::segments(z$lower[srow], y[i], z$upper[srow], y[i], col = "#0072B2", lwd = 3)
      graphics::points(z$median[srow], y[i], pch = 18, col = "#0072B2", cex = 1.5)
      graphics::mtext(sprintf("n=%s mc_se=%s", z$n_draws[srow], format(z$mc_se[srow], digits = 3)),
                      side = 4, line = 0.4, at = y[i], las = 1, cex = 0.72, col = "grey25")
    }
  }
  .acr_footnote(paste0("open circles = individual ", if (x$method == "ensemble") "members" else "draws",
                       "; blue bar+diamond = median and ", kind_label,
                       if (prob_scale) " | probability scale fixed [0,1]" else ""))
  invisible(data.frame(stratum = d_label, value = d$value,
                       threshold = if (is.null(threshold)) NA_real_ else threshold,
                       stringsAsFactors = FALSE))
}

#' @rdname plot.acr
#' @exportS3Method
plot.acr_event <- function(x, type = NULL, threshold = NULL, main = NULL, ...) {
  if (length(list(...))) .acr_abort("Unknown arguments in ...: {paste(names(list(...)),collapse=', ')}.")
  has_rl <- !is.null(x$return_levels) && nrow(x$return_levels)
  if (is.null(type)) type <- if (has_rl) "return_level" else "trajectory"
  if (!type %in% c("return_level", "trajectory", "heatmap"))
    .acr_abort("plot.acr_event type must be 'return_level', 'trajectory', or 'heatmap'.")
  hz <- x$hazard
  if (identical(type, "heatmap")) {
    if (!is.null(threshold))
      .acr_abort("The stage x year heatmap has a fixed [0,1] colour scale and draws no threshold; {.arg threshold} is not used here.")
    return(.acr_heatmap_stage_year(x$exposure, x$events, hz@hazard_id, main = main))
  }
  if (identical(type, "trajectory") && !is.null(threshold))
    .acr_abort("The event trajectory draws observed severities and no threshold line; {.arg threshold} is not used here (the stored hazard threshold is declared in the footnote).")
  unit <- if (!is.null(hz@parameters$unit)) hz@parameters$unit else hz@variable
  if (type == "return_level") {
    if (!has_rl)
      .acr_abort("No EVA return levels in this object (method='eva' required); use type='trajectory' for observed events. No return level is fabricated.")
    z <- x$return_levels
    sites <- sort(unique(z$.site_id))
    old <- .acr_plot_setup(); on.exit(graphics::par(old), add = TRUE)
    thr0 <- if (!is.null(threshold)) threshold else if (is.numeric(hz@threshold) && length(hz@threshold) == 1L) hz@threshold else NA_real_
    yr <- range(c(z$lower, z$upper, z$return_level, thr0), na.rm = TRUE)
    graphics::plot(NA, xlim = range(z$return_period_years), ylim = yr, log = "x",
                   xlab = "return period (years, log scale)",
                   ylab = sprintf("return level of %s (%s)", hz@variable, unit),
                   main = if (is.null(main)) paste0("EVA return levels: ", hz@hazard_id) else main)
    thr <- if (!is.null(threshold)) .acr_check_threshold(threshold, prob = FALSE)
           else if (is.numeric(hz@threshold) && length(hz@threshold) == 1L) hz@threshold else NULL
    if (!is.null(thr)) {
      graphics::abline(h = thr, col = "#D55E00", lty = 2, lwd = 1.6)
      graphics::text(min(z$return_period_years), thr + 0.02 * diff(yr),
                     sprintf("hazard threshold = %g %s", thr, unit),
                     adj = 0, cex = 0.75, col = "#D55E00")
    }
    for (j in seq_along(sites)) {
      zz <- z[z$.site_id == sites[j], , drop = FALSE]
      zz <- zz[order(zz$return_period_years), , drop = FALSE]
      col <- .acr_oi[(j - 1L) %% 8L + 1L]
      ok <- is.finite(zz$lower) & is.finite(zz$upper)
      if (sum(ok) >= 2L)
        graphics::polygon(c(zz$return_period_years[ok], rev(zz$return_period_years[ok])),
                          c(zz$upper[ok], rev(zz$lower[ok])),
                          col = grDevices::adjustcolor(col, 0.18), border = NA)
      graphics::lines(zz$return_period_years, zz$return_level, col = col,
                      lty = .acr_lty[(j - 1L) %% 8L + 1L], lwd = 2)
      graphics::points(zz$return_period_years, zz$return_level, col = col,
                       pch = .acr_pch[(j - 1L) %% 8L + 1L], cex = 1.2)
      na_i <- !is.finite(zz$return_level)
      if (any(na_i)) graphics::text(zz$return_period_years[na_i], yr[1], "NA", cex = 0.75, col = "grey40")
    }
    graphics::legend("topleft", legend = paste0(sites, " (n_blocks=",
                     vapply(sites, function(s) z$n_blocks[z$.site_id == s][1], numeric(1)), ")"),
                     col = .acr_oi[seq_along(sites)], pch = .acr_pch[seq_along(sites)],
                     lty = .acr_lty[seq_along(sites)], cex = 0.78, bg = "white", title = "site")
    .acr_footnote(sprintf("band = %s interval (conf=%s; measured coverage ~0.90-0.91 at nominal 95%%, Fase 1); per-site GEV, no pooling",
                          z$interval_method[1], z$conf[1]))
    return(invisible(as.data.frame(z)))
  }
  ev <- x$events
  old <- .acr_plot_setup(); on.exit(graphics::par(old), add = TRUE)
  if (!nrow(ev)) {
    graphics::plot(NA, xlim = c(0, 1), ylim = c(0, 1), xlab = "", ylab = "",
                   main = if (is.null(main)) paste0("Events: ", hz@hazard_id) else main)
    graphics::text(0.5, 0.55, "No events observed in the valid exposures\n(explicit zero count; mean severity/duration are NA, not 0)",
                   cex = 1.0, col = "grey25")
    .acr_footnote(sprintf("n_exposures=%d; absence of events is information about the observed cases, not proof of impossibility",
                          nrow(x$exposure)))
    return(invisible(as.data.frame(ev)))
  }
  graphics::plot(ev$year, ev$severity, pch = 16, col = "#0072B2",
                 xlab = "year", ylab = sprintf("event severity (%s, summed exceedance)", unit),
                 main = if (is.null(main)) paste0("Event trajectory: ", hz@hazard_id) else main)
  graphics::points(ev$year, ev$severity, pch = 1, col = "grey30")
  .acr_footnote(sprintf("each point = one event (n=%d); hazard threshold %g %s, duration %s; severity has no interval (observed events only)",
                        nrow(ev), hz@threshold, unit, hz@duration))
  invisible(as.data.frame(ev))
}

#' @rdname plot.acr
#' @exportS3Method
plot.acr_compound <- function(x, type = "forest", threshold = NULL, xlim = NULL,
                              main = NULL, ...) {
  if (length(list(...))) .acr_abort("Unknown arguments in ...: {paste(names(list(...)),collapse=', ')}.")
  if (!identical(type, "forest")) .acr_abort("plot.acr_compound type must be 'forest'.")
  threshold <- .acr_check_threshold(threshold)
  z <- x$joint_summary
  strat <- .acr_short_label(z, c("stage_id", "sowing_key", ".site_id"))
  label <- c(paste0(strat, " | joint"), paste0(strat, " | conditional"))
  est <- c(z$probability, z$conditional_probability)
  lo <- c(z$lower, z$conditional_lower); hi <- c(z$upper, z$conditional_upper)
  grp <- rep(c("joint", "conditional"), each = nrow(z))
  out <- .acr_forest(label, est, lo, hi, "probability per valid case",
    if (is.null(main)) paste0("Compound hazards: ", paste(x$hazard_ids, collapse = " + "),
                              " (", x$relation, ")") else main,
    "circle = joint, triangle = conditional, diamond = expected under independence",
    "bars = Wilson confidence interval; right = events/n (conditional: first-hazard cases); phi is case co-occurrence, not temporal overlap",
    threshold = threshold, xlim = xlim,
    right_label = c(paste0(z$compound_events, "/", z$n),
                    paste0("cond. n=", z$conditional_n)), group = grp)
  # overlay independence expectation on joint rows (top block)
  y_joint <- rev(seq_len(2L * nrow(z)))[seq_len(nrow(z))]
  graphics::points(z$expected_both_under_independence, y_joint, pch = 18,
                   col = "#D55E00", cex = 1.5)
  # No inside legend: it covered the conditional bars. Symbols are named in
  # the subtitle (circle/triangle/diamond) and in each row label.
  invisible(cbind(out, expected_under_independence =
                    c(z$expected_both_under_independence, rep(NA_real_, nrow(z)))))
}

#' @rdname plot.acr
#' @exportS3Method
plot.acr_forecast <- function(x, type = c("reliability", "roc"), main = NULL, ...) {
  if (length(list(...))) .acr_abort("Unknown arguments in ...: {paste(names(list(...)),collapse=', ')}.")
  type <- .acr_match_arg(type, c("reliability", "roc"), "type")
  if (type == "roc") {
    z <- x$roc
    if (!nrow(z)) .acr_abort("Forecast object has no ROC rows to plot.")
    strat_cols <- setdiff(names(z), c("threshold", "hit_rate", "false_alarm_rate",
                                      "true_positive", "false_positive", "false_negative",
                                      "true_negative", "auc"))
    strat <- if (length(strat_cols)) .acr_stratum_label(z, strat_cols) else rep("all", nrow(z))
    old <- .acr_plot_setup(); on.exit(graphics::par(old), add = TRUE)
    graphics::plot(NA, xlim = c(0, 1), ylim = c(0, 1),
                   xlab = "false-alarm rate", ylab = "hit rate",
                   main = if (is.null(main)) "ROC (hindcast verification)" else main)
    graphics::abline(0, 1, col = "grey55", lty = 2)
    graphics::mtext("no-discrimination diagonal", side = 3, line = -1, at = 0.75, cex = 0.72, col = "grey40")
    groups <- unique(strat)
    for (j in seq_along(groups)) {
      zz <- z[strat == groups[j], , drop = FALSE]
      zz <- zz[order(zz$false_alarm_rate, zz$hit_rate), , drop = FALSE]
      col <- .acr_oi[(j - 1L) %% 8L + 1L]
      graphics::lines(zz$false_alarm_rate, zz$hit_rate, col = col,
                      lty = .acr_lty[(j - 1L) %% 8L + 1L], lwd = 2, type = "s")
      graphics::points(zz$false_alarm_rate, zz$hit_rate, col = col,
                       pch = .acr_pch[(j - 1L) %% 8L + 1L], cex = 0.9)
    }
    short <- gsub("; ", "/", gsub("[A-Za-z_]+=", "", groups))
    auc_lab <- vapply(seq_along(groups), function(j) {
      a <- z$auc[strat == groups[j]][1]
      sprintf("%s AUC=%s", short[j],
              if (is.finite(a)) format(round(a, 3)) else "NA")
    }, character(1))
    graphics::legend("bottomright", auc_lab, col = .acr_oi[seq_along(groups)],
                     pch = .acr_pch[seq_along(groups)], lty = .acr_lty[seq_along(groups)],
                     cex = 0.75, bg = "white")
    .acr_footnote("discrimination only; read with reliability/calibration. Skill is not agronomic benefit | scales fixed [0,1]")
    return(invisible(as.data.frame(z)))
  }
  z <- x$reliability
  if (!nrow(z)) .acr_abort("Forecast object has no reliability bins to plot.")
  strat_cols <- setdiff(names(z), c("bin", "bin_lower", "bin_upper", "n", "sharpness",
                                    "forecast_probability", "observed_frequency", "lower", "upper"))
  strat <- if (length(strat_cols)) .acr_stratum_label(z, strat_cols) else rep("all", nrow(z))
  old <- graphics::par(mfrow = c(2, 1), mar = c(2.2, 5.4, 3.6, 2.2),
                       mgp = c(2.6, 0.7, 0), tcl = -0.35)
  on.exit(graphics::par(old), add = TRUE)
  graphics::plot(NA, xlim = c(0, 1), ylim = c(0, 1),
                 xlab = "", ylab = "observed frequency",
                 main = if (is.null(main)) "Reliability diagram (hindcast verification)" else main)
  graphics::abline(0, 1, col = "grey55", lty = 2)
  graphics::mtext("perfect calibration diagonal", side = 3, line = -1, at = 0.72, cex = 0.72, col = "grey40")
  groups <- unique(strat)
  for (j in seq_along(groups)) {
    zz <- z[strat == groups[j], , drop = FALSE]
    col <- .acr_oi[(j - 1L) %% 8L + 1L]
    graphics::segments(zz$forecast_probability, zz$lower, zz$forecast_probability, zz$upper,
                       col = col, lwd = 2)
    graphics::points(zz$forecast_probability, zz$observed_frequency, col = col,
                     pch = .acr_pch[(j - 1L) %% 8L + 1L],
                     cex = 0.8 + 1.6 * sqrt(pmax(zz$sharpness, 0)))
    na_bin <- !is.finite(zz$observed_frequency)
    if (any(na_bin)) {
      graphics::points(zz$forecast_probability[na_bin], rep(0.02, sum(na_bin)),
                       pch = 4, col = "grey40", cex = 1.2)
      graphics::text(zz$forecast_probability[na_bin], rep(0.07, sum(na_bin)),
                     paste0("NA n=", zz$n[na_bin]), cex = 0.68, col = "grey40")
    }
    ok_bin <- !na_bin
    graphics::text(zz$forecast_probability[ok_bin],
                   pmin(zz$upper[ok_bin] + 0.045, 0.97), paste0("n=", zz$n[ok_bin]),
                   cex = 0.68, col = "grey25")
  }
  if (length(groups) > 1L)
    graphics::legend("top", inset = c(0, -0.14),
                     gsub("; ", "/", gsub("[A-Za-z_]+=", "", groups)),
                     horiz = TRUE, bty = "n",
                     xpd = TRUE, col = .acr_oi[(seq_along(groups) - 1L) %% 8L + 1L],
                     pch = .acr_pch[(seq_along(groups) - 1L) %% 8L + 1L], cex = 0.75)
  graphics::par(mar = c(7.6, 5.4, 0.6, 2.2))
  # sharpness: aggregate bins over strata for the histogram strip
  bins <- sort(unique(z$bin))
  sharp <- vapply(bins, function(b) sum(z$n[z$bin == b]) / sum(z$n), numeric(1))
  centers <- vapply(bins, function(b) mean(c(z$bin_lower[z$bin == b][1], z$bin_upper[z$bin == b][1])), numeric(1))
  widths <- vapply(bins, function(b) z$bin_upper[z$bin == b][1] - z$bin_lower[z$bin == b][1], numeric(1))
  graphics::plot(NA, xlim = c(0, 1), ylim = c(0, max(sharp, 0.01) * 1.15),
                 xlab = "forecast probability", ylab = "sharpness",
                 main = "")
  graphics::rect(centers - widths / 2, 0, centers + widths / 2, sharp,
                 col = grDevices::adjustcolor("#56B4E9", 0.55), border = "#0072B2")
  .acr_footnote("bars = Wilson interval per bin; point size ~ sqrt(sharpness = share of cases); n labelled; x = NA bin. Calibration != discrimination != agronomic value | scales fixed [0,1]")
  invisible(as.data.frame(z))
}

#' @rdname plot.acr
#' @exportS3Method
plot.acr_balance <- function(x, type = "trajectory", main = NULL, ...) {
  if (length(list(...))) .acr_abort("Unknown arguments in ...: {paste(names(list(...)),collapse=', ')}.")
  if (!identical(type, "trajectory")) .acr_abort("plot.acr_balance type must be 'trajectory'.")
  z <- x$daily
  sites <- sort(unique(z$.site_id))
  old <- graphics::par(mfrow = c(2, 1), mar = c(2.2, 4.8, 4.4, 2.2),
                       mgp = c(2.6, 0.7, 0), tcl = -0.35)
  on.exit(graphics::par(old), add = TRUE)
  graphics::plot(NA, xlim = range(z$.date), ylim = range(c(z$depletion, z$raw, z$taw), na.rm = TRUE),
                 xlab = "", ylab = "root-zone depletion (mm)", xaxt = "n",
                 main = if (is.null(main)) "Water-balance trajectory" else main)
  for (j in seq_along(sites)) {
    zz <- z[z$.site_id == sites[j], , drop = FALSE]; zz <- zz[order(zz$.date), , drop = FALSE]
    col <- .acr_oi[(j - 1L) %% 8L + 1L]
    graphics::lines(zz$.date, zz$depletion, col = col, lty = .acr_lty[(j - 1L) %% 8L + 1L], lwd = 1.6)
    graphics::lines(zz$.date, zz$raw, col = col, lty = 3, lwd = 1)
    graphics::lines(zz$.date, zz$taw, col = col, lty = 2, lwd = 1)
  }
  graphics::axis.Date(1, at = pretty(range(z$.date), n = 6), format = "%Y-%m")
  # Legend above the panel, never covering the depletion trajectory.
  graphics::legend("top", inset = c(0, -0.20), horiz = TRUE, bty = "n", xpd = TRUE,
                   c(paste0(sites, " depletion"), "RAW (dotted)", "TAW (dashed)"),
                   col = c(.acr_oi[(seq_along(sites) - 1L) %% 8L + 1L], "grey30", "grey30"),
                   lty = c(.acr_lty[(seq_along(sites) - 1L) %% 8L + 1L], 3, 2), cex = 0.72)
  graphics::par(mar = c(7.6, 4.8, 0.6, 2.2))
  graphics::plot(NA, xlim = range(z$.date), ylim = c(0, 1), xlab = "date", xaxt = "n",
                 ylab = "Ks (1 = no stress)", main = "")
  graphics::abline(h = 1, col = "grey55", lty = 2)
  for (j in seq_along(sites)) {
    zz <- z[z$.site_id == sites[j], , drop = FALSE]; zz <- zz[order(zz$.date), , drop = FALSE]
    col <- .acr_oi[(j - 1L) %% 8L + 1L]
    graphics::lines(zz$.date, zz$ks, col = col, lty = .acr_lty[(j - 1L) %% 8L + 1L], lwd = 1.6)
  }
  graphics::axis.Date(1, at = pretty(range(z$.date), n = 6), format = "%Y-%m")
  .acr_footnote(sprintf("NA days break the line (not interpolated); n_days=%d, n_missing_depletion=%d | Ks scale fixed [0,1]",
                        nrow(z), sum(!is.finite(z$depletion))))
  invisible(as.data.frame(z))
}
