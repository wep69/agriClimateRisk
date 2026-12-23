.acr_period <- function(x, arg) {
  if (inherits(x, "Date")) d <- x else d <- suppressWarnings(as.Date(x))
  if (length(d) != 2L || anyNA(d) || d[2] < d[1]) {
    .acr_abort("{.arg {arg}} must contain two valid ordered dates: start and end.")
  }
  d
}

.acr_subset_period <- function(x, period, label = "period") {
  if (!inherits(x, "acr_weather")) .acr_abort("Internal scenario period subsetting requires an acr_weather object.")
  p <- .acr_period(period, label)
  d <- x$data[x$data$.date >= p[1] & x$data$.date <= p[2], , drop = FALSE]
  if (!nrow(d)) .acr_abort("The requested {label} contains no weather observations.")
  out <- x
  out$data <- d
  out$time$start <- min(d$.date)
  out$time$end <- max(d$.date)
  out$time$n_dates <- length(unique(d$.date))
  out$space$site_ids <- unique(d$.site_id)
  out$space$n_sites <- length(unique(d$.site_id))
  out$hash <- .acr_hash(list(parent = x$hash, period = as.character(p), data = d))
  out$provenance <- .acr_provenance("scenario_period_subset", x$hash, list(period = as.character(p), label = label))
  out
}

.acr_scenario_members <- function(future, scenario_metadata) {
  if (inherits(future, "acr_weather")) future <- list(member_1 = future)
  if (!is.list(future) || !length(future) || any(!vapply(future, inherits, logical(1), "acr_weather"))) {
    .acr_abort("{.arg future} must be an acr_weather object or a list of acr_weather climate-model members.")
  }
  labs <- names(future)
  if (is.null(labs) || any(!nzchar(labs)) || anyDuplicated(labs)) labs <- paste0("member_", seq_along(future))
  names(future) <- labs

  md <- scenario_metadata$members
  if (is.null(md)) {
    scalar_or <- function(x, default) {
      if (is.null(x)) rep(default, length(future))
      else if (length(x) == 1L) rep(as.character(x), length(future))
      else if (length(x) == length(future)) as.character(x)
      else .acr_abort("Scenario member metadata must be scalar or match the number of future members.")
    }
    md <- tibble::tibble(
      label = labs,
      gcm = scalar_or(scenario_metadata$gcm, "unspecified_gcm"),
      member = scalar_or(scenario_metadata$member, labs),
      ssp = scalar_or(scenario_metadata$ssp, "unspecified_ssp")
    )
  } else {
    if (!is.data.frame(md)) .acr_abort("scenario_metadata$members must be a data frame.")
    .acr_required_cols(md, c("label", "gcm", "member", "ssp"), "scenario_metadata$members")
    md <- tibble::as_tibble(md[, c("label", "gcm", "member", "ssp"), drop = FALSE])
    if (anyNA(md$label) || any(!nzchar(md$label)) || anyDuplicated(md$label)) .acr_abort("scenario_metadata$members$label must be unique and non-empty.")
    if (!setequal(md$label, labs)) .acr_abort("scenario_metadata$members$label must match the names of the future member list.")
    md <- md[match(labs, md$label), , drop = FALSE]
    if (anyNA(md$gcm) || anyNA(md$member) || anyNA(md$ssp) || any(!nzchar(md$gcm)) || any(!nzchar(md$member)) || any(!nzchar(md$ssp))) {
      .acr_abort("Every scenario member requires non-empty gcm, member, and ssp metadata.")
    }
  }
  list(members = future, metadata = md)
}

.acr_validate_scenario_calendar <- function(reference, members, scenario_metadata) {
  calendars <- c(reference$time$calendar, vapply(members, function(z) z$time$calendar, character(1)))
  if (any(calendars == "360_day")) {
    .acr_abort("The 360_day calendar cannot be converted silently to Gregorian dates. Provide a calendar-aware preprocessed input and document the conversion before scenario analysis.")
  }
  if (length(unique(calendars)) > 1L) {
    conv <- scenario_metadata$calendar_conversion
    if (is.null(conv) || !is.list(conv) || is.null(conv$method) || !.acr_scalar_chr(as.character(conv$method))) {
      .acr_abort("Reference and model calendars differ. An explicit documented scenario_metadata$calendar_conversion is required; automatic conversion is not performed.")
    }
    .acr_abort("Calendar conversion metadata were supplied, but conversion is intentionally not executed in the current version. Convert inputs explicitly before climaterisk_scenario().")
  }
  calendars[1]
}

.acr_scenario_site_match <- function(reference, model) {
  a <- sort(unique(reference$data$.site_id)); b <- sort(unique(model$data$.site_id))
  if (!identical(a, b)) .acr_abort("Reference and model member must contain the same site IDs for bias adjustment.")
  invisible(TRUE)
}

.acr_bias_vars <- function(reference, model, scenario_metadata) {
  common <- intersect(reference$schema$canonical, model$schema$canonical)
  vars <- scenario_metadata$bias_variables
  if (is.null(vars)) vars <- intersect(c("tmin", "tmax", "tmean", "precip"), common)
  vars <- unique(as.character(vars))
  miss <- setdiff(vars, common)
  if (length(miss)) .acr_abort("Bias-adjustment variables are absent from reference/model inputs: {paste(miss, collapse=', ')}.")
  if (!length(vars)) .acr_abort("No common variables are available for bias adjustment.")
  vars
}

.acr_validate_adjusted_weather <- function(x, tolerance = 1e-10) {
  d <- x$data
  if ("precip" %in% names(d)) {
    tiny <- is.finite(d$precip) & d$precip < 0 & d$precip >= -tolerance
    d$precip[tiny] <- 0
    if (any(d$precip < 0, na.rm = TRUE)) .acr_abort("Bias adjustment produced negative precipitation; the adjusted member was rejected.")
  }
  if (all(c("tmin", "tmax") %in% names(d)) && any(d$tmin > d$tmax, na.rm = TRUE)) {
    .acr_abort("Independent bias adjustment produced Tmin > Tmax. Use a physically consistent correction strategy rather than silently repairing the pair.")
  }
  for (rv in intersect(c("rh", "rhmin", "rhmax"), names(d))) if (any(d[[rv]] < 0 | d[[rv]] > 100, na.rm = TRUE)) .acr_abort("Bias adjustment produced relative humidity outside [0,100].")
  if ("wind" %in% names(d) && any(d$wind < 0, na.rm = TRUE)) .acr_abort("Bias adjustment produced negative wind speed.")
  if ("wind_gust" %in% names(d) && any(d$wind_gust < 0, na.rm = TRUE)) .acr_abort("Bias adjustment produced negative wind-gust speed.")
  x$data <- d
  x
}

.acr_bias_adjust_qmap <- function(reference, model, training_period, future_period, scenario_metadata, member_label) {
  if (!requireNamespace("qmap", quietly = TRUE)) .acr_abort("bias_adjustment='qmap' requires the optional R package qmap.")
  .acr_scenario_site_match(reference, model)
  ref_train <- .acr_subset_period(reference, training_period, "training_period in reference")
  mod_train <- .acr_subset_period(model, training_period, "training_period in model historical simulation")
  sim <- .acr_subset_period(model, future_period, "future_period")
  if (max(.acr_period(training_period, "training_period")) >= min(.acr_period(future_period, "future_period"))) {
    .acr_abort("training_period must end before future_period begins; future observations cannot leak into bias-adjustment training.")
  }
  vars <- .acr_bias_vars(reference, model, scenario_metadata)
  qstep <- if (is.null(scenario_metadata$qstep)) 0.05 else scenario_metadata$qstep
  if (!is.numeric(qstep) || length(qstep) != 1L || !is.finite(qstep) || qstep <= 0 || qstep >= 1) .acr_abort("scenario_metadata$qstep must lie in (0,1).")
  wet <- if (is.null(scenario_metadata$wet_day_threshold)) 0.1 else scenario_metadata$wet_day_threshold
  if (!is.numeric(wet) || length(wet) != 1L || !is.finite(wet) || wet < 0) .acr_abort("scenario_metadata$wet_day_threshold must be a non-negative precipitation amount in mm.")
  diag <- list(); k <- 0L
  for (site in unique(sim$data$.site_id)) {
    for (v in vars) {
      for (mo in 1:12) {
        ir <- reference$data$.site_id == site & reference$data$.date >= .acr_period(training_period, "training_period")[1] & reference$data$.date <= .acr_period(training_period, "training_period")[2] & as.integer(format(reference$data$.date, "%m")) == mo
        ih <- model$data$.site_id == site & model$data$.date >= .acr_period(training_period, "training_period")[1] & model$data$.date <= .acr_period(training_period, "training_period")[2] & as.integer(format(model$data$.date, "%m")) == mo
        is <- sim$data$.site_id == site & as.integer(format(sim$data$.date, "%m")) == mo
        obs <- reference$data[[v]][ir]; hist <- model$data[[v]][ih]; x <- sim$data[[v]][is]
        obs <- obs[is.finite(obs)]; hist <- hist[is.finite(hist)]
        if (length(obs) < 10L || length(hist) < 10L || !length(x)) .acr_abort("qmap requires at least 10 finite training values per site, variable, and month.")
        fit <- qmap::fitQmapQUANT(obs, hist, qstep = qstep, nboot = 1,
          wet.day = if (v == "precip") wet else FALSE)
        adj <- qmap::doQmapQUANT(x, fit, type = "linear")
        sim$data[[v]][is] <- as.numeric(adj)
        k <- k + 1L
        diag[[k]] <- tibble::tibble(member = member_label, .site_id = site, variable = v, month = mo,
          n_ref = length(obs), n_hist = length(hist), n_future = length(x),
          ref_mean = mean(obs), hist_mean = mean(hist), raw_future_mean = mean(x, na.rm = TRUE), adjusted_future_mean = mean(adj, na.rm = TRUE),
          backend = "qmap", method = "QUANT", trend_preserving = FALSE)
      }
    }
  }
  sim <- .acr_validate_adjusted_weather(sim)
  sim$hash <- .acr_hash(list(parent = model$hash, backend = "qmap", training_period = as.character(training_period), future_period = as.character(future_period), data = sim$data))
  sim$provenance <- .acr_provenance("scenario_bias_qmap", model$hash, list(member = member_label, training_period = as.character(training_period), future_period = as.character(future_period), qstep = qstep, wet_day_threshold = wet))
  list(weather = sim, diagnostics = tibble::as_tibble(do.call(rbind, diag)), backend_version = as.character(utils::packageVersion("qmap")))
}

.acr_py_dataarray <- function(xr, pd, values, dates, unit) {
  da <- xr$DataArray(as.numeric(values), dims = list("time"), coords = list(time = pd$to_datetime(as.character(dates))))
  da$attrs[["units"]] <- unit
  da
}

.acr_bias_adjust_xsdba <- function(reference, model, training_period, future_period, scenario_metadata, member_label) {
  if (!requireNamespace("reticulate", quietly = TRUE)) .acr_abort("bias_adjustment='xsdba' requires the optional R package reticulate.")
  if (!reticulate::py_module_available("xsdba")) .acr_abort("Python module xsdba is not available in the active reticulate environment.")
  .acr_scenario_site_match(reference, model)
  if (max(.acr_period(training_period, "training_period")) >= min(.acr_period(future_period, "future_period"))) .acr_abort("training_period must end before future_period begins; future observations cannot leak into bias-adjustment training.")
  ref_train <- .acr_subset_period(reference, training_period, "training_period in reference")
  mod_train <- .acr_subset_period(model, training_period, "training_period in model historical simulation")
  sim <- .acr_subset_period(model, future_period, "future_period")
  vars <- .acr_bias_vars(reference, model, scenario_metadata)
  nquantiles <- if (is.null(scenario_metadata$nquantiles)) 20L else as.integer(scenario_metadata$nquantiles)
  if (length(nquantiles) != 1L || is.na(nquantiles) || nquantiles < 5L) .acr_abort("scenario_metadata$nquantiles must be an integer >= 5.")
  method <- if (is.null(scenario_metadata$xsdba_method)) "QuantileDeltaMapping" else as.character(scenario_metadata$xsdba_method)
  if (!method %in% c("QuantileDeltaMapping", "EmpiricalQuantileMapping")) .acr_abort("scenario_metadata$xsdba_method must be QuantileDeltaMapping or EmpiricalQuantileMapping in the current version.")
  xsdba <- reticulate::import("xsdba", delay_load = FALSE)
  xr <- reticulate::import("xarray", delay_load = FALSE)
  pd <- reticulate::import("pandas", delay_load = FALSE)
  diag <- list(); k <- 0L
  for (site in unique(sim$data$.site_id)) {
    for (v in vars) {
      rr <- ref_train$data[ref_train$data$.site_id == site, , drop = FALSE]
      hh <- mod_train$data[mod_train$data$.site_id == site, , drop = FALSE]
      ss <- sim$data[sim$data$.site_id == site, , drop = FALSE]
      okr <- is.finite(rr[[v]]); okh <- is.finite(hh[[v]])
      if (sum(okr) < 30L || sum(okh) < 30L || !nrow(ss)) .acr_abort("xsdba requires at least 30 finite training values per site and variable.")
      unit <- model$units[[v]]
      ref_da <- .acr_py_dataarray(xr, pd, rr[[v]][okr], rr$.date[okr], unit)
      hist_da <- .acr_py_dataarray(xr, pd, hh[[v]][okh], hh$.date[okh], unit)
      sim_da <- .acr_py_dataarray(xr, pd, ss[[v]], ss$.date, unit)
      kind <- if (v == "precip") "*" else "+"
      if (method == "QuantileDeltaMapping") {
        fit <- xsdba$QuantileDeltaMapping$train(ref = ref_da, hist = hist_da, nquantiles = nquantiles, group = "time.month", kind = kind)
      } else {
        fit <- xsdba$EmpiricalQuantileMapping$train(ref = ref_da, hist = hist_da, nquantiles = nquantiles, group = "time.month", kind = kind)
      }
      adj <- fit$adjust(sim = sim_da, extrapolation = "constant", interp = "linear")
      vals <- as.numeric(reticulate::py_to_r(adj$values))
      sim$data[[v]][sim$data$.site_id == site] <- vals
      k <- k + 1L
      diag[[k]] <- tibble::tibble(member = member_label, .site_id = site, variable = v,
        n_ref = sum(okr), n_hist = sum(okh), n_future = length(vals), ref_mean = mean(rr[[v]][okr]), hist_mean = mean(hh[[v]][okh]),
        raw_future_mean = mean(ss[[v]], na.rm = TRUE), adjusted_future_mean = mean(vals, na.rm = TRUE), backend = "xsdba", method = method,
        trend_preserving = method == "QuantileDeltaMapping")
    }
  }
  sim <- .acr_validate_adjusted_weather(sim)
  sim$hash <- .acr_hash(list(parent = model$hash, backend = "xsdba", method = method, training_period = as.character(training_period), future_period = as.character(future_period), data = sim$data))
  sim$provenance <- .acr_provenance("scenario_bias_xsdba", model$hash, list(member = member_label, method = method, training_period = as.character(training_period), future_period = as.character(future_period)))
  pyver <- tryCatch(as.character(reticulate::py_config()$version), error = function(e) NA_character_)
  xsver <- tryCatch(as.character(reticulate::py_to_r(xsdba$`__version__`)), error = function(e) NA_character_)
  list(weather = sim, diagnostics = tibble::as_tibble(do.call(rbind, diag)), backend_version = xsver, python_version = pyver)
}

.acr_scenario_analyse <- function(weather, crop, hazards, dots) {
  if (!is.null(dots[["sowing_dates"]])) {
    if (length(dots[["sowing_dates"]]) < 2L) .acr_abort("Scenario sowing-window mode requires at least two candidate sowing_dates.")
    args <- list(x = weather, crop = crop, hazards = hazards, sowing_dates = dots[["sowing_dates"]],
      constraints = dots$constraints, objectives = dots$objectives, completion_min = dots$completion_min,
      pareto = if (is.null(dots$pareto)) TRUE else dots$pareto, weights = dots$weights,
      deadline = dots$deadline, fatal_hazards = dots$fatal_hazards, soil = dots$soil, balance_args = dots$balance_args)
    args <- args[!vapply(args, is.null, logical(1))]
    return(list(mode = "sowing", result = do.call(climaterisk_sowing, args)))
  }
  if (is.null(dots[["sowing_date"]])) .acr_abort("Scenario analysis requires ...$sowing_date for fixed-date risk or ...$sowing_dates for sowing-window analysis.")
  stage <- climaterisk_stage(weather, crop, dots[["sowing_date"]])
  risks <- list(); events <- list(); balance <- NULL
  for (h in hazards) {
    src <- weather
    if (h@type %in% c("water_deficit", "water_excess")) {
      if (is.null(dots$soil)) .acr_abort("Water-balance hazards in scenario risk mode require ...$soil.")
      if (is.null(balance)) {
        bargs <- dots$balance_args; if (is.null(bargs)) bargs <- list()
        balance <- do.call(climaterisk_balance, c(list(x = weather, crop = crop, soil = dots$soil), bargs))
      }
      src <- balance
    }
    hs <- .acr_filter_stage_for_hazard(stage, h)
    ev <- climaterisk_extremes(src, h, crop = crop, stages = hs)
    pr <- climaterisk_probability(ev, group_by = c("hazard_id", "stage_id", ".site_id"), min_n = 1L)
    events[[h@hazard_id]] <- ev; risks[[h@hazard_id]] <- pr
  }
  list(mode = "risk", result = list(stage = stage, risks = risks, events = events, balance = balance))
}

.acr_scenario_metrics <- function(analysis) {
  if (analysis$mode == "sowing") {
    o <- analysis$result
    metrics <- c("completion_probability", .acr_risk_metric_cols(names(o$candidates)))
    rows <- lapply(metrics, function(m) {
      tibble::tibble(.site_id = o$candidates$.site_id, sowing_key = o$candidates$sowing_key,
        stage_id = NA_character_, hazard_id = if (startsWith(m, "risk_")) sub("^risk_", "", m) else NA_character_, metric = m, value = as.numeric(o$candidates[[m]]))
    })
    return(tibble::as_tibble(do.call(rbind, rows)))
  }
  rows <- list(); k <- 0L
  for (id in names(analysis$result$risks)) {
    z <- analysis$result$risks[[id]]$probability
    if (!nrow(z)) next
    k <- k + 1L
    rows[[k]] <- tibble::tibble(.site_id = z$.site_id,
      sowing_key = if ("sowing_date" %in% names(z)) ifelse(is.na(z$sowing_date), NA_character_, format(z$sowing_date, "%m-%d")) else NA_character_,
      stage_id = if ("stage_id" %in% names(z)) z$stage_id else NA_character_, hazard_id = id,
      metric = paste0("risk_", id), value = z$probability)
  }
  if (!length(rows)) return(tibble::tibble(.site_id=character(), sowing_key=character(), stage_id=character(), hazard_id=character(), metric=character(), value=double()))
  tibble::as_tibble(do.call(rbind, rows))
}

.acr_scenario_window <- function(analysis) {
  if (analysis$mode != "sowing") return(tibble::tibble())
  o <- analysis$result
  rows <- lapply(split(seq_len(nrow(o$candidates)), o$candidates$.site_id), function(ii) {
    z <- o$candidates[ii, , drop = FALSE]
    feas <- sort(unique(z$sowing_key[z$is_feasible %in% TRUE]))
    pareto <- sort(unique(z$sowing_key[z$pareto %in% TRUE]))
    tibble::tibble(.site_id = z$.site_id[1], n_candidates = nrow(z), n_evaluable = sum(z$evaluable), n_feasible = length(feas),
      feasible_fraction = if (sum(z$evaluable) > 0L) length(feas)/sum(z$evaluable) else NA_real_,
      feasible_dates = paste(feas, collapse = ";"), pareto_dates = paste(pareto, collapse = ";"))
  })
  tibble::as_tibble(do.call(rbind, rows))
}

.acr_scenario_change <- function(base, future, member_meta, comparison) {
  key <- c(".site_id", "sowing_key", "stage_id", "hazard_id", "metric")
  a <- base; names(a)[names(a) == "value"] <- "baseline_value"
  b <- future; names(b)[names(b) == "value"] <- "future_value"
  a$.join_key <- .acr_group_key(a, key)
  b$.join_key <- .acr_group_key(b, key)
  if (anyDuplicated(a$.join_key) || anyDuplicated(b$.join_key)) {
    .acr_abort("Baseline/future scenario metric keys are not unique within one member; aggregate the source result before scenario comparison.")
  }
  z <- merge(b, a[, c(".join_key", "baseline_value"), drop = FALSE], by = ".join_key", all = FALSE, sort = FALSE)
  z$.join_key <- NULL
  if (!nrow(z)) .acr_abort("No comparable baseline/future metric strata remain for one scenario member.")
  z$delta <- z$future_value - z$baseline_value
  z$ratio <- ifelse(is.finite(z$baseline_value) & abs(z$baseline_value) > sqrt(.Machine$double.eps), z$future_value/z$baseline_value, NA_real_)
  z$comparison_value <- switch(comparison, absolute = z$future_value, delta = z$delta, ratio = z$ratio)
  z$label <- member_meta$label; z$gcm <- member_meta$gcm; z$member <- member_meta$member; z$ssp <- member_meta$ssp
  tibble::as_tibble(z)
}

.acr_scenario_agreement <- function(change, conf = 0.95) {
  if (!nrow(change)) return(tibble::tibble())
  keys <- c(".site_id", "sowing_key", "stage_id", "hazard_id", "metric")
  sp <- split(seq_len(nrow(change)), .acr_group_key(change, keys))
  alpha <- (1-conf)/2
  rows <- lapply(sp, function(ii) {
    z <- change[ii, , drop = FALSE]; d <- z$delta[is.finite(z$delta)]; f <- z$future_value[is.finite(z$future_value)]
    sgn <- sign(d); agree <- if (length(sgn)) max(mean(sgn > 0), mean(sgn < 0), mean(sgn == 0)) else NA_real_
    direction <- if (!length(sgn)) NA_character_ else if (all(sgn > 0)) "increase" else if (all(sgn < 0)) "decrease" else if (all(sgn == 0)) "no_change" else "mixed"
    q <- if (length(f)) stats::quantile(f, c(alpha, .5, 1-alpha), na.rm = TRUE, names = FALSE) else rep(NA_real_, 3)
    first <- z[1, keys, drop = FALSE]
    sd_f <- if(length(f)>1)stats::sd(f) else NA_real_
    cbind(first, tibble::tibble(n_members = length(unique(z$label)), mean_future = if(length(f))mean(f) else NA_real_, sd_future = sd_f,
      mc_se_mean_future = if(length(f)>1) sd_f/sqrt(length(f)) else NA_real_,
      lower = q[1], median = q[2], upper = q[3],
      interval_method = "member_dispersion_quantiles_not_confidence_interval",
      mean_delta = if(length(d))mean(d) else NA_real_, direction = direction, direction_agreement = agree,
      mc_se_direction_agreement = if(length(sgn)) sqrt(agree*(1-agree)/length(sgn)) else NA_real_,
      status = if(length(unique(z$label))<5L) "small_ensemble_dispersion_only" else "ok"))
  })
  tibble::as_tibble(do.call(rbind, rows))
}

.acr_window_change <- function(base_window, future_window, member_meta) {
  if (!nrow(base_window) || !nrow(future_window)) return(tibble::tibble())
  z <- merge(future_window, base_window, by = ".site_id", suffixes = c("_future", "_baseline"), all = FALSE, sort = FALSE)
  split_dates <- function(x) if (is.na(x) || !nzchar(x)) character() else strsplit(x, ";", fixed = TRUE)[[1]]
  rows <- lapply(seq_len(nrow(z)), function(i) {
    b <- split_dates(z$feasible_dates_baseline[i]); f <- split_dates(z$feasible_dates_future[i])
    inter <- intersect(b, f); uni <- union(b, f)
    tibble::tibble(.site_id = z$.site_id[i], label = member_meta$label, gcm = member_meta$gcm, member = member_meta$member, ssp = member_meta$ssp,
      n_feasible_baseline = z$n_feasible_baseline[i], n_feasible_future = z$n_feasible_future[i], n_feasible_delta = z$n_feasible_future[i]-z$n_feasible_baseline[i],
      feasible_fraction_delta = z$feasible_fraction_future[i]-z$feasible_fraction_baseline[i],
      retained_dates = paste(inter, collapse=";"), added_dates = paste(setdiff(f,b), collapse=";"), lost_dates = paste(setdiff(b,f), collapse=";"),
      jaccard = if(length(uni)) length(inter)/length(uni) else 1)
  })
  tibble::as_tibble(do.call(rbind, rows))
}

#' Compare agroclimatic risk under historical and future climate scenarios
#'
#' Runs an identical crop and hazard definition on a reference climate and on
#' one or more future climate-model members. Optional bias adjustment is
#' trained only on the declared historical training period. The current version
#' never converts climate calendars silently and never treats bias adjustment
#' as mandatory.
#'
#' @param reference Historical/reference `acr_weather` observations.
#' @param future One `acr_weather` model member or a named list of members. Each
#'   member may contain both historical-training and future periods.
#' @param crop `AcrCrop` definition.
#' @param hazards List of `AcrHazard` definitions applied identically to
#'   baseline and future periods.
#' @param baseline_period Two dates defining the reference analysis period.
#' @param future_period Two dates defining the future analysis period.
#' @param bias_adjustment `none`, `qmap`, or `xsdba`.
#' @param training_period Two dates used only to train bias adjustment. Required
#'   for `qmap` and `xsdba`, and must end before the future period begins.
#' @param comparison `absolute`, `delta`, or `ratio` for the primary comparison column.
#' @param scenario_metadata Named list containing scenario ID, GCM/member/SSP
#'   metadata, optional bias variables and backend settings.
#' @param backend `auto`, `native`, `qmap`, or `xsdba`. It must be compatible
#'   with `bias_adjustment`.
#' @param ... Analysis arguments. Supply `sowing_date` for fixed-date hazard
#'   risk, or `sowing_dates` for sowing-window analysis. Sowing mode also accepts
#'   `constraints`, `objectives`, `completion_min`, `pareto`, `weights`,
#'   `deadline`, `fatal_hazards`, `soil`, and `balance_args`.
#' @return An S3 `acr_scenario` object containing baseline results, member
#'   results, changes, ensemble agreement, optional sowing-window shifts, bias
#'   diagnostics, and an S7 `AcrScenarioSpec`.
#' @export
#' @seealso [AcrScenarioSpec()], [climaterisk_uncertainty()], [climaterisk_partition()], [climaterisk_bias_adjust()]
#'   Extended executable examples are installed in
#'   `inst/examples/climaterisk_scenario.R`.
#' @references
#'
#'   Hawkins, E. and Sutton, R. (2009). The potential to narrow
#'   uncertainty in regional climate predictions. Bulletin of the
#'   American Meteorological Society, 90(8), 1095-1107.
#'
#'   Cannon, A. J., Sobie, S. R. and Murdock, T. Q. (2015). Bias
#'   correction of GCM precipitation by quantile mapping: how well do
#'   methods preserve changes in quantiles and extremes? Journal of
#'   Climate, 28(17), 6938-6959.
#' @examples
#'
#' d <- read.csv(system.file("extdata", "acr_demo_cmip.csv",
#'                           package = "agriClimateRisk"))
#' mk <- function(x) climaterisk_weather(
#'   x, station = "station", lon = "lon", lat = "lat",
#'   variables = c(tmin = "tmin", tmax = "tmax",
#'                 precip = "precip"),
#'   units = c(tmin = "degC", tmax = "degC", precip = "mm"))
#' ref <- mk(d[d$role == "reference", ])
#' labs <- unique(d$label[d$role != "reference"])
#' fut <- lapply(labs, function(l) mk(d[d$label == l, ]))
#' names(fut) <- labs
#' md <- unique(d[d$role != "reference",
#'                c("label", "gcm", "member", "ssp")])
#' crop <- climaterisk_crop(
#'   "maize", "demo",
#'   stages = data.frame(
#'     stage_id = c("emergence", "flowering", "maturity"),
#'     thermal_end = c(50, 180, 300)),
#'   thermal = list(tbase = 10, tupper = 40),
#'   source = "synthetic teaching")
#' h <- climaterisk_hazard("flowering heat", "heat",
#'                         hazard_id = "heat30", threshold = 30,
#'                         duration = 2,
#'                         vulnerability = list(flowering = 1))
#' sc <- climaterisk_scenario(
#'   ref, fut, crop, list(h),
#'   baseline_period = c("1991-01-01", "1995-12-31"),
#'   future_period = c("2041-01-01", "2045-12-31"),
#'   scenario_metadata = list(scenario_id = "demo", members = md),
#'   sowing_date = "02-01")
#' sc$ensemble_agreement
climaterisk_scenario <- function(
  reference,
  future,
  crop,
  hazards,
  baseline_period,
  future_period,
  bias_adjustment = c("none", "qmap", "xsdba"),
  training_period = NULL,
  comparison = c("absolute", "delta", "ratio"),
  scenario_metadata = list(),
  backend = "auto",
  ...
) {
  if (!inherits(reference, "acr_weather")) .acr_abort("{.arg reference} must inherit from acr_weather.")
  if (!.acr_is_crop(crop)) .acr_abort("{.arg crop} must be an AcrCrop.")
  if (!is.list(hazards) || !length(hazards) || any(!vapply(hazards, .acr_is_hazard, logical(1)))) .acr_abort("{.arg hazards} must be a non-empty list of AcrHazard objects.")
  if (!is.list(scenario_metadata)) .acr_abort("{.arg scenario_metadata} must be a list.")
  bias_adjustment <- .acr_match_arg(bias_adjustment, c("none", "qmap", "xsdba"), "bias_adjustment")
  comparison <- .acr_match_arg(comparison, c("absolute", "delta", "ratio"), "comparison")
  backend <- .acr_match_arg(backend, c("auto", "native", "qmap", "xsdba"), "backend")
  if (bias_adjustment == "none" && backend %in% c("qmap", "xsdba")) .acr_abort("An explicit bias-adjustment backend cannot be selected when bias_adjustment='none'.")
  if (bias_adjustment != "none" && backend == "native") .acr_abort("backend='native' cannot execute qmap or xsdba bias adjustment.")
  if (backend %in% c("qmap", "xsdba") && backend != bias_adjustment) .acr_abort("Explicit backend must match bias_adjustment.")
  if (backend == "auto") backend <- if (bias_adjustment == "none") "native" else bias_adjustment

  bp <- .acr_period(baseline_period, "baseline_period"); fp <- .acr_period(future_period, "future_period")
  if (fp[1] <= bp[2]) .acr_warn("future_period starts before or within the baseline period. This is allowed only for deliberate hindcast comparisons.")
  tp <- if (is.null(training_period)) as.Date(character()) else .acr_period(training_period, "training_period")
  if (bias_adjustment != "none" && !length(tp)) .acr_abort("{.arg training_period} is required when bias adjustment is requested.")
  if (length(tp) && tp[2] >= fp[1]) .acr_abort("training_period must end before future_period begins. Future-period leakage into bias-adjustment training is prohibited.")

  fm <- .acr_scenario_members(future, scenario_metadata)
  calendar <- .acr_validate_scenario_calendar(reference, fm$members, scenario_metadata)
  base_weather <- .acr_subset_period(reference, bp, "baseline_period")
  dots <- list(...)
  allowed_dots <- c("sowing_date", "sowing_dates", "constraints", "objectives", "completion_min", "pareto", "weights", "deadline", "fatal_hazards", "soil", "balance_args")
  unknown <- setdiff(names(dots), allowed_dots)
  if (length(unknown)) .acr_abort("Unknown arguments in ...: {paste(unknown, collapse=', ')}.")
  if (!is.null(dots[["sowing_date"]]) && !is.null(dots[["sowing_dates"]])) .acr_abort("Supply either ...$sowing_date or ...$sowing_dates, not both.")

  base_analysis <- .acr_scenario_analyse(base_weather, crop, hazards, dots)
  base_metrics <- .acr_scenario_metrics(base_analysis)
  base_window <- .acr_scenario_window(base_analysis)

  member_results <- list(); member_metrics <- list(); changes <- list(); windows <- list(); bias_diag <- list(); adjusted_weather <- list()
  for (i in seq_along(fm$members)) {
    label <- fm$metadata$label[i]; model <- fm$members[[i]]
    if (bias_adjustment == "qmap") {
      adj <- .acr_bias_adjust_qmap(reference, model, tp, fp, scenario_metadata, label)
      fw <- adj$weather; bias_diag[[label]] <- adj$diagnostics
    } else if (bias_adjustment == "xsdba") {
      adj <- .acr_bias_adjust_xsdba(reference, model, tp, fp, scenario_metadata, label)
      fw <- adj$weather; bias_diag[[label]] <- adj$diagnostics
    } else {
      fw <- .acr_subset_period(model, fp, "future_period")
      bias_diag[[label]] <- tibble::tibble(member = label, backend = "none", method = "none", trend_preserving = NA)
    }
    adjusted_weather[[label]] <- fw
    an <- .acr_scenario_analyse(fw, crop, hazards, dots)
    if (an$mode != base_analysis$mode) .acr_abort("Internal scenario analysis mode mismatch.")
    member_results[[label]] <- an$result
    mt <- .acr_scenario_metrics(an); mm <- fm$metadata[i, , drop = FALSE]
    mt$label <- mm$label; mt$gcm <- mm$gcm; mt$member <- mm$member; mt$ssp <- mm$ssp
    member_metrics[[label]] <- mt
    changes[[label]] <- .acr_scenario_change(base_metrics, mt[, setdiff(names(mt), c("label","gcm","member","ssp")), drop = FALSE], mm, comparison)
    windows[[label]] <- .acr_window_change(base_window, .acr_scenario_window(an), mm)
  }
  future_tbl <- tibble::as_tibble(do.call(rbind, member_metrics))
  change_tbl <- tibble::as_tibble(do.call(rbind, changes))
  bias_tbl <- tibble::as_tibble(do.call(rbind, bias_diag))
  window_tbl <- if (any(vapply(windows, nrow, integer(1)) > 0L)) tibble::as_tibble(do.call(rbind, windows[vapply(windows, nrow, integer(1)) > 0L])) else tibble::tibble()
  agreement <- .acr_scenario_agreement(change_tbl)

  scenario_id <- scenario_metadata$scenario_id
  if (is.null(scenario_id) || !.acr_scalar_chr(as.character(scenario_id))) scenario_id <- paste0("scenario_", substr(.acr_hash(list(bp, fp, fm$metadata, bias_adjustment)), 1, 10))
  spec <- AcrScenarioSpec(
    scenario_id = as.character(scenario_id), baseline_period = as.character(bp), future_period = as.character(fp),
    gcm = as.character(fm$metadata$gcm), member = as.character(fm$metadata$member), ssp = as.character(fm$metadata$ssp),
    calendar = calendar, bias_adjustment = bias_adjustment, training_period = if(length(tp)) as.character(tp) else character(),
    spatial_resolution = if(is.null(scenario_metadata$spatial_resolution)) NULL else scenario_metadata$spatial_resolution,
    provenance = list(source = scenario_metadata$source, calendar_conversion = scenario_metadata$calendar_conversion,
      bias_backend = backend, comparison = comparison, members = fm$metadata)
  )
  S7::validate(spec)

  .acr_new_s3("acr_scenario",
    spec = spec, mode = base_analysis$mode, baseline_result = base_analysis$result, member_results = member_results,
    baseline = base_metrics, future = future_tbl, change = change_tbl, ensemble_agreement = agreement,
    baseline_window = base_window, window_change = window_tbl, bias_diagnostics = bias_tbl,
    adjusted_weather = adjusted_weather, scenario_metadata = fm$metadata, comparison = comparison,
    definitions = list(crop = crop, hazards = hazards, analysis_mode = base_analysis$mode),
    uncertainty = list(member_spread = agreement, decomposition = "available through climaterisk_uncertainty(method='decompose')"),
    provenance = .acr_provenance("climaterisk_scenario", .acr_hash(list(reference$hash, lapply(fm$members, function(z) z$hash))),
      list(scenario_id = as.character(scenario_id), bias_adjustment = bias_adjustment, backend = backend, baseline_period = as.character(bp), future_period = as.character(fp), training_period = if(length(tp))as.character(tp)else character())))
}

#' @exportS3Method
print.acr_scenario <- function(x, ...) {
  .acr_compact_print(x, "acr_scenario", c(
    paste0("scenario: ", x$spec@scenario_id), paste0("mode: ", x$mode),
    paste0("members: ", nrow(x$scenario_metadata)), paste0("bias adjustment: ", x$spec@bias_adjustment),
    paste0("change rows: ", nrow(x$change))))
}
#' @exportS3Method
summary.acr_scenario <- function(object, ...) object$ensemble_agreement
#' @exportS3Method
as.data.frame.acr_scenario <- function(x, row.names = NULL, optional = FALSE, ...) as.data.frame(x$change, row.names = row.names, optional = optional)
