.acr_event_input <- function(x, hazard) {
  if (inherits(x,"acr_weather")) return(list(data=x$data, hash=x$hash, weather_hash=x$hash, crop_id=NA_character_, source="weather"))
  if (inherits(x,"acr_balance")) return(list(data=x$daily, hash=.acr_hash(x$daily), weather_hash=x$provenance$input_hash, crop_id=x$provenance$crop_id, source="balance"))
  .acr_abort("{.arg x} must inherit from 'acr_weather' or 'acr_balance'.")
}

.acr_compare_hazard <- function(v, direction, threshold) {
  switch(direction,
    above = v > threshold,
    below = v < threshold,
    at_or_above = v >= threshold,
    at_or_below = v <= threshold,
    .acr_abort("Unsupported hazard direction {.val {direction}}.")
  )
}

.acr_eval_clause <- function(d, clause) {
  .acr_validate_clause(clause)
  v <- as.character(clause$variable)
  if (!v %in% names(d)) .acr_abort("Multivariate hazard clause requires variable {.val {v}}, which is absent from the input.")
  x <- d[[v]]
  if (clause$direction == "between") return(x >= clause$lower & x <= clause$upper)
  .acr_compare_hazard(x, clause$direction, clause$threshold)
}

.acr_hazard_flags <- function(d, h) {
  multi <- h@type %in% c("disease_favorable","lodging_proxy")
  if (!multi) {
    if (!h@variable %in% names(d)) .acr_abort("Hazard variable {.val {h@variable}} is not present in the input.")
    flag <- .acr_compare_hazard(d[[h@variable]], h@direction, h@threshold)
    return(list(flag=flag, valid=!is.na(flag), clause_flags=NULL, variables=h@variable))
  }
  clauses <- h@parameters$clauses
  flags <- lapply(clauses, function(cl) .acr_eval_clause(d, cl))
  mat <- do.call(cbind, flags)
  valid <- apply(!is.na(mat),1,all)
  flag <- apply(mat,1,function(z) if(anyNA(z)) NA else all(z))
  colnames(mat) <- vapply(clauses, function(cl) as.character(cl$variable), character(1))
  list(flag=flag, valid=valid, clause_flags=mat, variables=unique(vapply(clauses,function(cl)as.character(cl$variable),character(1))))
}

.acr_severity <- function(v, h) {
  if (h@aggregation=="duration") return(length(v))
  if (h@aggregation=="degree_excess") return(sum(pmax(v-h@threshold,0),na.rm=TRUE))
  if (h@aggregation=="degree_deficit") return(sum(pmax(h@threshold-v,0),na.rm=TRUE))
  if (h@aggregation=="stress_deficit") return(sum(pmax(h@threshold-v,0),na.rm=TRUE))
  if (h@aggregation=="max") return(max(v,na.rm=TRUE))
  if (h@aggregation=="min") return(min(v,na.rm=TRUE))
  sum(v,na.rm=TRUE)
}


# --- Fase 1 EVA: native GEV block-maxima fit with return levels -----------
# Annual blocks are formed per site (never pooled across sites), only from
# calendar years meeting a completeness threshold, with a minimum of 20
# blocks (warning below 30).  Return levels use profile likelihood; delta SE on the
# observed-information covariance; failures are reported via `status`,
# never as a silent NA or a raw model object alone.
.acr_gev_nll <- function(par, x) {
  mu <- par[1]; sigma <- exp(par[2]); xi <- par[3]
  z <- (x - mu) / sigma
  if (abs(xi) < 1e-8) return(sum(log(sigma) + z + exp(-z)))
  t <- 1 + xi * z
  if (any(t <= 0)) return(1e10 + sum(pmin(t, 0)^2) * 1e6)
  sum(log(sigma) + (1 + 1/xi) * log(t) + t^(-1/xi))
}

.acr_gev_fit <- function(x) {
  start <- c(mean(x), log(max(stats::sd(x), 1e-6)), 0.05)
  fit <- tryCatch(stats::optim(start, .acr_gev_nll, x = x, method = "BFGS",
                               hessian = TRUE, control = list(maxit = 500)),
                  error = function(e) NULL)
  if (is.null(fit) || fit$convergence != 0L)
    return(list(status = "optimisation_failed", params = NULL, vcov = NULL))
  par <- fit$par; par[2] <- exp(par[2])
  names(par) <- c("location", "scale", "shape")
  # Delta transform for scale: vcov on (mu, log sigma, xi) -> (mu, sigma, xi)
  vc <- tryCatch(solve(fit$hessian), error = function(e) NULL)
  if (!is.null(vc)) {
    J <- diag(c(1, par[2], 1)); vc <- J %*% vc %*% J
    dimnames(vc) <- list(names(par), names(par))
    if (any(!is.finite(vc)) || any(diag(vc) < 0)) vc <- NULL
  }
  list(status = if (is.null(vc)) "hessian_failed_no_interval" else "ok",
       params = par, vcov = vc, nll = fit$value)
}

.acr_gev_return_level <- function(par, period) {
  mu <- par[1]; sigma <- par[2]; xi <- par[3]
  yp <- -log(1 - 1/period)
  if (abs(xi) < 1e-8) return(mu - sigma * log(yp))
  mu + sigma/xi * (yp^(-xi) - 1)
}


# Profile-likelihood interval for a GEV return level: reparameterise the
# location through the return level and profile over (log scale, shape).
# Delta intervals undercover badly at n=20-30 (simulated coverage 0.83-0.86
# at nominal 95% in the Fase 1 simulation); profile intervals are the
# reported interval, delta SE is retained as a scale summary.
.acr_gev_profile_rl <- function(x, fit, period, conf) {
  if (is.null(fit$params)) return(c(NA_real_, NA_real_))
  yp <- -log(1 - 1/period)
  rl_hat <- .acr_gev_return_level(fit$params, period)
  crit <- stats::qchisq(conf, 1)
  prof_dev <- function(rl) {
    obj <- function(q) {
      sigma <- exp(q[1]); xi <- q[2]
      mu <- if (abs(xi) < 1e-8) rl + sigma * log(yp)
            else rl - sigma/xi * (yp^(-xi) - 1)
      .acr_gev_nll(c(mu, log(sigma), xi), x)
    }
    o <- tryCatch(stats::optim(c(log(fit$params[2]), fit$params[3]), obj,
                               method = "BFGS", control = list(maxit = 300)),
                  error = function(e) NULL)
    if (is.null(o) || !is.finite(o$value)) return(1e6)
    min(2 * (o$value - fit$nll), 1e6)
  }
  find_root <- function(direction) {
    step <- max(0.25, abs(rl_hat) * 0.02)
    lo <- rl_hat; hi <- rl_hat + direction * step
    for (i in 1:60) {
      if (prof_dev(hi) > crit) {
        return(tryCatch(stats::uniroot(function(v) prof_dev(v) - crit,
          interval = sort(c(lo, hi)), tol = 1e-4)$root,
          error = function(e) NA_real_))
      }
      lo <- hi; step <- step * 1.6; hi <- hi + direction * step
      if (abs(hi - rl_hat) > 1e4) return(NA_real_)
    }
    NA_real_
  }
  c(find_root(-1), find_root(1))
}

.acr_eva_native <- function(d, hazard, eva) {
  allowed <- c("type", "return_periods", "conf", "min_blocks", "min_completeness")
  unknown <- setdiff(names(eva), allowed)
  if (length(unknown)) .acr_abort("Unknown {.arg eva} settings: {paste(unknown, collapse=', ')}. Supported: {paste(allowed, collapse=', ')}.")
  type <- if (is.null(eva$type)) "GEV" else eva$type
  if (!identical(type, "GEV")) .acr_abort("EVA type {.val {type}} is not implemented; only type='GEV' annual block maxima are supported in this version (no silent GP/POT approximation).")
  periods <- if (is.null(eva$return_periods)) c(5, 10, 20, 50, 100) else eva$return_periods
  if (!is.numeric(periods) || !length(periods) || any(!is.finite(periods)) || any(periods <= 1))
    .acr_abort("{.arg eva$return_periods} must contain finite return periods greater than 1 year.")
  conf <- if (is.null(eva$conf)) 0.95 else eva$conf
  if (!.acr_scalar_finite(conf) || conf <= 0 || conf >= 1) .acr_abort("{.arg eva$conf} must lie in (0,1).")
  min_blocks <- if (is.null(eva$min_blocks)) 20L else eva$min_blocks
  if (!.acr_scalar_finite(min_blocks) || min_blocks < 10 || min_blocks != as.integer(min_blocks))
    .acr_abort("{.arg eva$min_blocks} must be one integer >= 10 (default 20); a 3-parameter GEV on fewer blocks is not defensible.")
  min_comp <- if (is.null(eva$min_completeness)) 0.95 else eva$min_completeness
  if (!.acr_scalar_finite(min_comp) || min_comp <= 0 || min_comp > 1)
    .acr_abort("{.arg eva$min_completeness} must lie in (0,1].")
  var <- hazard@variable
  if (!var %in% names(d)) .acr_abort("Hazard variable {.val {var}} is not present in the input.")
  above <- hazard@direction %in% c("above", "at_or_above")
  zcrit <- stats::qnorm(1 - (1 - conf)/2)
  models <- list(); rl_rows <- list(); block_rows <- list()
  for (site in sort(unique(d$.site_id))) {
    dd <- d[d$.site_id == site, , drop = FALSE]
    years <- sort(unique(.acr_year(dd$.date)))
    vals <- numeric(); used_years <- integer(); excluded <- integer()
    for (yr in years) {
      dy <- dd[.acr_year(dd$.date) == yr, , drop = FALSE]
      expected <- as.integer(as.Date(paste0(yr, "-12-31")) - as.Date(paste0(yr, "-01-01"))) + 1L
      v <- dy[[var]]; n_obs <- sum(is.finite(v))
      completeness <- n_obs / expected
      block_rows[[length(block_rows) + 1L]] <- tibble::tibble(
        .site_id = site, year = yr, expected_days = expected, n_observed = n_obs,
        completeness = completeness, used = completeness >= min_comp)
      if (completeness < min_comp) { excluded <- c(excluded, yr); next }
      vals <- c(vals, if (above) max(v, na.rm = TRUE) else -min(v, na.rm = TRUE))
      used_years <- c(used_years, yr)
    }
    if (length(vals) < min_blocks)
      .acr_abort("EVA at site {.val {site}} has only {length(vals)} complete annual blocks (minimum {min_blocks}); partial years are excluded, never pooled across sites. Supply a longer complete series or lower eva$min_blocks explicitly (minimum 10).")
    if (length(vals) < 30L)
      .acr_warn("EVA at site {.val {site}} uses {length(vals)} annual blocks (< 30): return-level intervals are wide and shape estimates unstable; interpret with the reported interval, not the point level.")
    fit <- .acr_gev_fit(vals)
    models[[site]] <- c(fit, list(site = site, n_blocks = length(vals),
      years_used = used_years, years_excluded_partial = excluded,
      direction = hazard@direction, variable = var,
      block_extrema = if (above) vals else -vals))
    for (per in periods) {
      if (is.null(fit$params)) {
        rl_rows[[length(rl_rows) + 1L]] <- tibble::tibble(
          .site_id = site, variable = var, direction = hazard@direction,
          return_period_years = per, exceedance_probability = 1/per,
          return_level = NA_real_, lower = NA_real_, upper = NA_real_,
          se = NA_real_, conf = conf, n_blocks = length(vals),
          interval_method = "profile_likelihood", status = fit$status)
        next
      }
      rl <- .acr_gev_return_level(fit$params, per)
      se <- NA_real_
      if (!is.null(fit$vcov)) {
        eps <- pmax(abs(fit$params) * 1e-6, 1e-8)
        grad <- vapply(1:3, function(j) {
          pp <- fit$params; pp[j] <- pp[j] + eps[j]
          pm <- fit$params; pm[j] <- pm[j] - eps[j]
          (.acr_gev_return_level(pp, per) - .acr_gev_return_level(pm, per)) / (2 * eps[j])
        }, numeric(1))
        v <- as.numeric(t(grad) %*% fit$vcov %*% grad)
        if (is.finite(v) && v >= 0) se <- sqrt(v)
      }
      level <- if (above) rl else -rl
      prof <- .acr_gev_profile_rl(vals, fit, per, conf)
      lo <- prof[1]; hi <- prof[2]
      interval_ok <- all(is.finite(prof))
      if (!interval_ok && is.finite(se)) { lo <- rl - zcrit * se; hi <- rl + zcrit * se }
      if (!above) { tmp <- lo; lo <- -hi; hi <- -tmp }
      rl_rows[[length(rl_rows) + 1L]] <- tibble::tibble(
        .site_id = site, variable = var, direction = hazard@direction,
        return_period_years = per, exceedance_probability = 1/per,
        return_level = level, lower = lo, upper = hi, se = se, conf = conf,
        n_blocks = length(vals), interval_method = if (interval_ok) "profile_likelihood" else "delta_observed_information_fallback",
        status = if (interval_ok) "ok" else if (is.finite(se)) "profile_failed_delta_fallback" else fit$status)
    }
  }
  list(models = models,
       return_levels = tibble::as_tibble(do.call(rbind, rl_rows)),
       blocks = tibble::as_tibble(do.call(rbind, block_rows)),
       settings = list(type = "GEV", return_periods = periods, conf = conf,
                       min_blocks = as.integer(min_blocks), min_completeness = min_comp,
                       pooling = "none_per_site", interval_method = "profile_likelihood",
                       interval_coverage_note = "Nominal 95% profile interval measured coverage 0.904/0.913/0.910 at n=20/30/50 blocks (GEV xi=0.1, RL20, 1000 reps) in Fase 1 simulation; intervals are approximate, wider uncertainty remains at small n."))
}

#' Detect agroclimatic extreme, stress, and multivariate favorable events
#'
#' Detects scalar threshold/run events and the current version multivariate
#' disease-favorable or lodging-proxy rules. Events can be aligned with dynamic
#' crop stages. Disease-favorable events are weather opportunities, not disease
#' incidence. Lodging-proxy events are not mechanistic lodging probabilities.
#'
#' @param x `acr_weather` or `acr_balance` object.
#' @param hazard `AcrHazard` definition.
#' @param crop Optional `AcrCrop` used for metadata/compatibility.
#' @param stages Optional `acr_stage` object used to restrict/label stage exposure.
#' @param method `threshold`, `runs`, or `eva`. EVA fits a native per-site GEV
#'   to complete annual blocks and reports return levels with intervals.
#' @param eva Named EVA settings: `type` (only `"GEV"`), `return_periods`,
#'   `conf`, `min_blocks` (default 20, minimum 10), `min_completeness`
#'   (default 0.95 of calendar days). Unknown settings error.
#' @param backend `native` (default). `extRemes` is no longer used silently:
#'   requesting it errors and directs to the native GEV, whose return levels
#'   are validated in-package.
#' @param na_policy How missing values affect run detection (`propagate`,
#'   `break_run`, `omit`). In all policies an exposure containing missing
#'   hazard-variable days is invalid for probability denominators: missing
#'   days are never recoded as event-free. `omit` is only allowed for
#'   single-step scalar events.
#' @param exposure_window Without stages, `"calendar_year"` (default) requires
#'   the full calendar year for a valid annual exposure; a partial year is
#'   invalid with `exposure_status="partial_calendar_year"`. `"observed"`
#'   explicitly declares the observed span as the exposure window (status
#'   `"observed_window_declared"`, with a warning) for short-window studies.
#' @param ... Reserved backend arguments.
#' @return An S3 `acr_event` object.
#' @export
#' @seealso [climaterisk_hazard()], [climaterisk_probability()], [climaterisk_extremes_trend()], [climaterisk_pot()]
#'   Extended executable examples are installed in
#'   `inst/examples/climaterisk_extremes.R`.
#' @references
#'
#'   Coles, S. (2001). An Introduction to Statistical Modeling
#'   of Extreme Values. Springer.
#'
#'   IPCC (2021). Climate Change 2021: The Physical Science Basis.
#'   Annex VI: Climatic impact-driver and extreme indices. Cambridge
#'   University Press.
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
#' head(ev$events)
#' ev$exposure
climaterisk_extremes <- function(
  x,
  hazard,
  crop = NULL,
  stages = NULL,
  method = c("threshold", "runs", "eva"),
  eva = list(),
  backend = c("native", "extRemes"),
  na_policy = c("propagate", "break_run", "omit"),
  exposure_window = c("calendar_year", "observed"),
  ...
) {
  if (!.acr_is_hazard(hazard)) .acr_abort("{.arg hazard} must be an AcrHazard.")
  if (!is.null(crop) && !.acr_is_crop(crop)) .acr_abort("{.arg crop} must be NULL or an AcrCrop.")
  if (!is.null(crop) && length(hazard@vulnerability) && length(names(hazard@vulnerability))) {
    bad_stage <- setdiff(names(hazard@vulnerability), crop@stages$stage_id)
    if (length(bad_stage)) .acr_abort("Hazard vulnerability references crop stages that do not exist: {paste(bad_stage, collapse=', ')}.")
  }
  method <- .acr_match_arg(method,c("threshold","runs","eva"),"method")
  backend <- .acr_match_arg(backend,c("native","extRemes"),"backend")
  na_policy <- .acr_match_arg(na_policy,c("propagate","break_run","omit"),"na_policy")
  exposure_window <- .acr_match_arg(exposure_window,c("calendar_year","observed"),"exposure_window")
  if (backend=="extRemes") .acr_abort("backend='extRemes' is not used in this version: EVA is the native per-site GEV (method='eva', backend='native') with return levels and intervals; the former pooled extRemes adapter was removed rather than silently approximated.")
  if (length(list(...))) .acr_abort("Unknown arguments in ...: {paste(names(list(...)),collapse=', ')}.")
  multi <- hazard@type %in% c("disease_favorable","lodging_proxy")
  if (multi && (method=="eva" || backend=="extRemes")) .acr_abort("Extreme-value analysis is not defined for multivariate proxy rules.")
  if (na_policy=="omit" && hazard@duration>1L) .acr_abort("na_policy='omit' is not allowed for multi-step runs because removing dates can create artificial continuity.")
  if (multi && na_policy=="omit") .acr_abort("na_policy='omit' is not allowed for multivariate rules because all clause variables define exposure completeness.")
  inp <- .acr_event_input(x,hazard); d <- inp$data
  if (!is.null(stages)) {
    if (!inherits(stages,"acr_stage")) .acr_abort("{.arg stages} must inherit from 'acr_stage'.")
    if (!is.null(stages$provenance$input_hash) && !identical(stages$provenance$input_hash,inp$weather_hash)) .acr_abort("The stage object and event input do not descend from the same weather object.")
    if (!is.null(crop) && !identical(stages$crop_id,crop@crop_id)) .acr_abort("The supplied stage object and crop have different crop IDs.")
  }
  if (!is.null(crop) && !is.na(inp$crop_id) && !identical(inp$crop_id,crop@crop_id)) .acr_abort("The water-balance input was computed for a different crop ID.")
  if (!".site_id" %in% names(d) || !".date" %in% names(d)) .acr_abort("Input must contain .site_id and .date.")
  if (anyDuplicated(paste(d$.site_id,d$.date))) .acr_abort("Duplicated site/date rows must be resolved before event detection.")
  z <- .acr_stage_join_daily(d,stages)
  if (!nrow(z)) .acr_warn("No weather/balance rows overlap the supplied stage windows.")
  z$.year <- if (is.null(stages)) .acr_year(z$.date) else .acr_year(z$sowing_date)
  hf <- .acr_hazard_flags(z,hazard)
  z$.flag <- hf$flag
  z$.valid_exposure <- hf$valid
  if (!is.null(hf$clause_flags)) {
    for (j in seq_len(ncol(hf$clause_flags))) z[[paste0(".clause_",j)]] <- hf$clause_flags[,j]
  }
  keys <- c(".site_id",".year")
  if (!is.null(stages)) keys <- c(keys,"sowing_id","sowing_date","stage_id")
  keystr <- interaction(z[keys],drop=TRUE,lex.order=TRUE)
  split_i <- split(seq_len(nrow(z)),keystr)
  ev <- list(); expo <- list(); k <- e <- 0L
  for (ii in split_i) {
    zz <- z[ii,,drop=FALSE]
    valid <- zz$.valid_exposure %in% TRUE
    if (all(c(".exposure_start",".exposure_end") %in% names(zz))) {
      exposure_start <- zz$.exposure_start[1]; exposure_end <- zz$.exposure_end[1]
      window_kind <- "stage_window"
    } else if (exposure_window=="calendar_year") {
      exposure_start <- as.Date(paste0(zz$.year[1],"-01-01"))
      exposure_end <- as.Date(paste0(zz$.year[1],"-12-31"))
      window_kind <- "calendar_year"
    } else {
      exposure_start <- min(zz$.date); exposure_end <- max(zz$.date)
      window_kind <- "observed_window_declared"
    }
    expected_steps <- as.integer(exposure_end-exposure_start)+1L
    n_dates <- length(unique(zz$.date[zz$.date>=exposure_start & zz$.date<=exposure_end]))
    complete_dates <- n_dates == expected_steps
    n_missing <- sum(!valid)
    exposure_status <- if (!complete_dates && window_kind=="calendar_year") "partial_calendar_year"
      else if (!complete_dates) "incomplete_window_dates"
      else if (n_missing>0L) "missing_values_in_window"
      else if (window_kind=="observed_window_declared") "observed_window_declared"
      else "complete"
    e <- e+1L
    expo[[e]] <- tibble::tibble(.site_id=zz$.site_id[1],year=zz$.year[1],sowing_id=zz$sowing_id[1],sowing_date=zz$sowing_date[1],stage_id=zz$stage_id[1],
      exposure_start=exposure_start,exposure_end=exposure_end,expected_steps=expected_steps,n_steps=nrow(zz),n_valid=sum(valid),n_missing=n_missing,
      completeness=sum(valid)/expected_steps,complete_dates=complete_dates,exposure_status=exposure_status,
      valid_exposure=complete_dates && n_missing==0L)
    zz <- zz[order(zz$.date),,drop=FALSE]
    chunk_id <- cumsum(c(1L, as.integer(diff(zz$.date)!=1)))
    chunk_runs <- lapply(split(seq_len(nrow(zz)),chunk_id), function(cc) {
      rr <- .acr_run_groups(zz$.flag[cc],break_on_na=TRUE)
      if (!nrow(rr)) return(NULL)
      rr$start <- cc[rr$start]; rr$end <- cc[rr$end]; rr
    })
    chunk_runs <- chunk_runs[!vapply(chunk_runs,is.null,logical(1))]
    runs <- if (length(chunk_runs)) do.call(rbind,chunk_runs) else data.frame(start=integer(),end=integer(),duration=integer())
    runs <- runs[runs$duration>=hazard@duration,,drop=FALSE]
    if (!nrow(runs)) next
    for (r in seq_len(nrow(runs))) {
      jj <- runs$start[r]:runs$end[r]
      k <- k+1L
      if (multi) {
        peak <- NA_real_; severity <- length(jj); threshold <- NA_real_; variable <- paste(hf$variables,collapse="+")
      } else {
        vals <- zz[[hazard@variable]][jj]
        peak <- if(hazard@direction %in% c("above","at_or_above")) max(vals,na.rm=TRUE) else min(vals,na.rm=TRUE)
        severity <- .acr_severity(vals,hazard); threshold <- as.numeric(hazard@threshold); variable <- hazard@variable
      }
      ev[[k]] <- tibble::tibble(event_id=paste0(hazard@hazard_id,"_",k),hazard_id=hazard@hazard_id,hazard_type=hazard@type,
        .site_id=zz$.site_id[1],year=zz$.year[1],sowing_id=zz$sowing_id[1],sowing_date=zz$sowing_date[1],stage_id=zz$stage_id[1],
        event_start=min(zz$.date[jj]),event_end=max(zz$.date[jj]),duration=length(jj),peak=peak,severity=severity,
        threshold=threshold,variable=variable,direction=if(multi) "all_clauses" else hazard@direction)
    }
  }
  events <- if (length(ev)) tibble::as_tibble(do.call(rbind,ev)) else tibble::tibble(event_id=character(),hazard_id=character(),hazard_type=character(),.site_id=character(),year=integer(),sowing_id=character(),sowing_date=as.Date(character()),stage_id=character(),event_start=as.Date(character()),event_end=as.Date(character()),duration=integer(),peak=double(),severity=double(),threshold=double(),variable=character(),direction=character())
  exposure <- if (length(expo)) tibble::as_tibble(do.call(rbind,expo)) else tibble::tibble()
  if (nrow(exposure)) {
    n_partial <- sum(exposure$exposure_status=="partial_calendar_year")
    n_missing_exp <- sum(exposure$exposure_status=="missing_values_in_window")
    if (n_partial>0L) .acr_warn("{n_partial} exposure(s) are partial calendar years and are invalid for probability denominators (exposure_status='partial_calendar_year'); declare exposure_window='observed' only for an explicitly short-window estimand.")
    if (n_missing_exp>0L) .acr_warn("{n_missing_exp} exposure(s) contain missing hazard-variable days and are invalid for probability denominators under every na_policy (missing days are not event-free days).")
    if (exposure_window=="observed" && is.null(stages)) .acr_warn("exposure_window='observed': the observed span is declared as the exposure window; probabilities are short-window probabilities, not annual probabilities.")
  }
  eva_model <- NULL; return_levels <- NULL
  if (method=="eva") {
    if (multi) .acr_abort("Extreme-value analysis is not defined for multivariate proxy rules.")
    eva_model <- .acr_eva_native(d, hazard, eva)
    return_levels <- eva_model$return_levels
  } else if (length(eva)) {
    .acr_warn("{.arg eva} settings were supplied but method != 'eva'; they were ignored.")
  }
  .acr_new_s3("acr_event",events=events,daily_flags=tibble::as_tibble(z),exposure=exposure,hazard=hazard,crop_id=if(!is.null(crop)) crop@crop_id else inp$crop_id,
    stage_aligned=!is.null(stages),eva_model=eva_model,return_levels=return_levels,
    diagnostics=list(na_policy=na_policy,method=method,backend="native",exposure_window=exposure_window,multivariate=multi,
      n_invalid_exposures=if(nrow(exposure)) sum(!exposure$valid_exposure) else 0L,
      exposure_status_counts=if(nrow(exposure)) table(exposure$exposure_status) else NULL,
      eva_settings=if(is.null(eva_model)) NULL else eva_model$settings,
      interpretation=hazard@parameters$interpretation),
    provenance=.acr_provenance("climaterisk_extremes",inp$hash,list(hazard_id=hazard@hazard_id)))
}

#' @exportS3Method
print.acr_event <- function(x, ...) .acr_compact_print(x,"acr_event",c(paste0("hazard: ",x$hazard@hazard_id),paste0("events: ",nrow(x$events)),paste0("exposures: ",nrow(x$exposure)),paste0("stage aligned: ",x$stage_aligned)))
#' @exportS3Method
summary.acr_event <- function(object, ...) tibble::tibble(hazard_id=object$hazard@hazard_id,n_events=nrow(object$events),n_exposures=nrow(object$exposure),mean_duration=if(nrow(object$events)) mean(object$events$duration) else NA_real_,mean_severity=if(nrow(object$events)) mean(object$events$severity) else NA_real_,status=if(nrow(object$events)) "ok" else "no_events_observed_mean_undefined")
#' @exportS3Method
as.data.frame.acr_event <- function(x,row.names=NULL,optional=FALSE,...) as.data.frame(x$events,row.names=row.names,optional=optional)
