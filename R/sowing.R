.acr_sowing_event_probability <- function(ev, expected_stage_ids = NULL) {
  ex <- ev$exposure
  if (!nrow(ex)) return(tibble::tibble())
  ex <- ex[ex$valid_exposure %in% TRUE, , drop = FALSE]
  if (!nrow(ex)) return(tibble::tibble())
  ex$sowing_key <- format(ex$sowing_date, "%m-%d")
  case_key <- paste(ex$.site_id, ex$sowing_id, sep = "\r")
  cases <- split(seq_len(nrow(ex)), case_key)
  ex_case <- do.call(rbind, lapply(cases, function(ii) {
    z <- ex[ii, , drop = FALSE]
    observed_stages <- unique(stats::na.omit(z$stage_id))
    stage_complete <- is.null(expected_stage_ids) || all(expected_stage_ids %in% observed_stages)
    tibble::tibble(.site_id=z$.site_id[1], sowing_id=z$sowing_id[1],
      sowing_date=z$sowing_date[1], sowing_key=z$sowing_key[1], year=z$year[1],
      valid_exposure=all(z$valid_exposure %in% TRUE) && stage_complete)
  }))
  ex_case <- tibble::as_tibble(ex_case)
  ex_case <- ex_case[ex_case$valid_exposure %in% TRUE, , drop = FALSE]
  if (!nrow(ex_case)) return(tibble::tibble())
  ex_case$occurred <- FALSE
  if (nrow(ev$events)) {
    event_key <- unique(paste(ev$events$.site_id, ev$events$sowing_id, sep = "\r"))
    ex_case$occurred <- paste(ex_case$.site_id, ex_case$sowing_id, sep = "\r") %in% event_key
  }
  key <- interaction(ex_case[c(".site_id", "sowing_key")], drop = TRUE, lex.order = TRUE)
  sp <- split(seq_len(nrow(ex_case)), key)
  rows <- lapply(sp, function(ii) {
    z <- ex_case[ii, , drop = FALSE]; n <- nrow(z); k <- sum(z$occurred)
    ci <- .acr_wilson(k, n, 0.95)[1, ]
    tibble::tibble(.site_id = z$.site_id[1], sowing_key = z$sowing_key[1], n = n,
      events = k, probability = k/n, se = sqrt((k/n)*(1-k/n)/n), mc_se = NA_real_,
      lower = ci[1], upper = ci[2], interval_method = "wilson",
      status = .acr_prob_status(k, n, 10L))
  })
  tibble::as_tibble(do.call(rbind, rows))
}

.acr_normalize_objectives <- function(metrics, objectives) {
  risk_metrics <- grep("^risk_", metrics, value = TRUE)
  if (is.null(objectives)) {
    out <- c(completion_probability = "maximize")
    if (length(risk_metrics)) out <- c(out, stats::setNames(rep("minimize", length(risk_metrics)), risk_metrics))
    return(out)
  }
  if (is.data.frame(objectives)) {
    .acr_required_cols(objectives, c("metric", "direction"), "objectives")
    out <- as.character(objectives$direction); names(out) <- as.character(objectives$metric)
  } else if (is.character(objectives) && !is.null(names(objectives))) out <- objectives
  else .acr_abort("{.arg objectives} must be NULL, a named character vector, or a data frame with metric/direction.")
  if (is.null(names(out)) || any(!nzchar(names(out))) || anyDuplicated(names(out))) .acr_abort("Objective metric names must be unique and non-empty.")
  if (any(!names(out) %in% metrics)) .acr_abort("Unknown objective metrics: {paste(setdiff(names(out), metrics), collapse=', ')}.")
  if (any(!out %in% c("minimize", "maximize"))) .acr_abort("Objective directions must be 'minimize' or 'maximize'.")
  out
}

.acr_normalize_constraints <- function(constraints, metrics) {
  if (is.null(constraints)) return(data.frame(metric=character(), operator=character(), value=double()))
  if (is.data.frame(constraints)) {
    .acr_required_cols(constraints, c("metric", "operator", "value"), "constraints")
    out <- constraints[, c("metric", "operator", "value"), drop = FALSE]
  } else if (is.list(constraints) && length(constraints)) {
    if (is.null(names(constraints)) || any(!nzchar(names(constraints))) || anyDuplicated(names(constraints))) .acr_abort("List constraints must have unique non-empty metric names.")
    rows <- list(); k <- 0L
    for (nm in names(constraints)) {
      z <- constraints[[nm]]
      if (!is.list(z) || is.null(z$operator) || is.null(z$value)) .acr_abort("List constraints must use named entries with operator and value.")
      k <- k + 1L; rows[[k]] <- data.frame(metric=nm, operator=as.character(z$operator), value=as.numeric(z$value))
    }
    out <- do.call(rbind, rows)
  } else .acr_abort("{.arg constraints} must be NULL, a data frame, or a named list of operator/value rules.")
  out$metric <- as.character(out$metric); out$operator <- as.character(out$operator); out$value <- as.numeric(out$value)
  if (any(!out$metric %in% metrics)) .acr_abort("Unknown constraint metrics: {paste(setdiff(out$metric, metrics), collapse=', ')}.")
  if (any(!out$operator %in% c("<", "<=", ">", ">=", "=="))) .acr_abort("Constraint operators must be one of <, <=, >, >=, ==.")
  if (anyNA(out$value) || any(!is.finite(out$value))) .acr_abort("Constraint values must be finite.")
  out
}

.acr_apply_constraint <- function(x, op, value) switch(op,
  "<" = x < value, "<=" = x <= value, ">" = x > value, ">=" = x >= value, "==" = x == value)

.acr_pareto_rows <- function(df, objectives, feasible) {
  out <- rep(NA, nrow(df)); ok <- feasible & stats::complete.cases(df[, names(objectives), drop = FALSE])
  idx <- which(ok); if (!length(idx)) return(out)
  val <- as.matrix(df[idx, names(objectives), drop = FALSE])
  for (j in seq_along(objectives)) if (objectives[j] == "maximize") val[, j] <- -val[, j]
  keep <- rep(TRUE, nrow(val))
  for (i in seq_len(nrow(val))) {
    for (j in seq_len(nrow(val))) {
      if (i == j) next
      if (all(val[j, ] <= val[i, ]) && any(val[j, ] < val[i, ])) { keep[i] <- FALSE; break }
    }
  }
  out[idx] <- keep; out[feasible & !stats::complete.cases(df[, names(objectives), drop = FALSE])] <- NA
  out[!feasible] <- FALSE
  out
}

.acr_weighted_utility <- function(df, objectives, weights, group, eligible = rep(TRUE, nrow(df))) {
  if (is.null(weights)) return(rep(NA_real_, nrow(df)))
  if (!is.numeric(weights) || is.null(names(weights)) || any(!nzchar(names(weights))) || anyDuplicated(names(weights)) || any(weights < 0) || !all(names(weights) %in% names(objectives)) || sum(weights) <= 0) {
    .acr_abort("{.arg weights} must be a named non-negative numeric vector over objective metrics with positive sum.")
  }
  if (!setequal(names(weights), names(objectives))) .acr_abort("{.arg weights} must name every objective metric exactly once.")
  weights <- weights[names(objectives)] / sum(weights)
  if (length(eligible) != nrow(df)) .acr_abort("Internal utility eligibility length mismatch.")
  eligible <- eligible %in% TRUE
  out <- rep(NA_real_, nrow(df)); sp <- split(which(eligible), group[eligible])
  for (ii in sp) {
    z <- df[ii, names(objectives), drop = FALSE]
    if (!all(stats::complete.cases(z))) next
    score <- matrix(0, nrow=nrow(z), ncol=ncol(z))
    for (j in seq_len(ncol(z))) {
      v <- z[[j]]; rng <- range(v)
      if (diff(rng) == 0) s <- rep(1, length(v)) else s <- (v-rng[1])/diff(rng)
      if (objectives[j] == "minimize") s <- 1-s
      score[,j] <- s
    }
    out[ii] <- as.numeric(score %*% weights)
  }
  out
}

.acr_widen_risk <- function(risk_long, candidates) {
  if (!nrow(risk_long)) return(candidates)
  out <- candidates
  for (hid in unique(risk_long$hazard_id)) {
    cols <- intersect(c(".site_id","sowing_key","probability","se","mc_se","lower","upper","status"), names(risk_long))
    z <- risk_long[risk_long$hazard_id == hid, cols, drop=FALSE]
    names(z)[names(z)=="probability"] <- paste0("risk_", hid)
    for (nm in intersect(c("se","mc_se","lower","upper","status"), names(z)))
      names(z)[names(z)==nm] <- paste0("risk_", hid, "_", nm)
    out <- merge(out, z, by=c(".site_id","sowing_key"), all.x=TRUE, sort=FALSE)
  }
  tibble::as_tibble(out)
}

#' Evaluate probabilistic crop sowing windows
#'
#' Evaluates candidate sowing dates using cycle-completion probability and one
#' or more auditable hazard probabilities. Hard constraints are applied before
#' Pareto dominance. No weighted utility is computed unless the user supplies
#' explicit weights.
#'
#' @param x `acr_weather` or `AcrPlan`.
#' @param crop `AcrCrop`; may be omitted when `x` is an `AcrPlan` containing a crop.
#' @param hazards List of `AcrHazard` objects; may be omitted for a populated plan.
#' @param sowing_dates Candidate dates or `MM-DD` strings; may be omitted for a populated plan.
#' @param constraints Explicit hard constraints as a data frame with `metric`,
#'   `operator`, `value`, or a named list of operator/value rules.
#' @param objectives Named directions (`minimize`/`maximize`) or data frame.
#' @param completion_min Optional explicit lower bound on completion probability.
#' @param pareto Identify Pareto-efficient feasible dates.
#' @param weights Optional explicit weights for a min-max normalized utility.
#' @param uncertainty Optional named uncertainty specification stored in the sowing result for a later explicit `climaterisk_uncertainty()` call. It is not executed implicitly.
#' @param backend `auto` or `native` in the current version.
#' @param ... Optional named arguments: `deadline`; `fatal_hazards`; `balance`
#'   (precomputed `acr_balance`) or `soil` plus water-balance arguments for
#'   water-deficit/water-excess hazards.
#' @return An S3 `acr_sowing` object.
#' @export
#' @seealso [climaterisk_completion()], [climaterisk_compare()], [climaterisk_zarc()]
#'   Extended executable examples are installed in
#'   `inst/examples/climaterisk_sowing.R`.
#' @references
#'
#'   Pareto, V. (1896). Cours d'economie politique. Rouge.
#'   (Non-dominated solutions are used here only with declared objectives
#'   and constraints; no preference is inferred.)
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
#' crop <- climaterisk_crop(
#'   "maize", "demo",
#'   stages = data.frame(
#'     stage_id = c("emergence", "vegetative", "flowering",
#'                  "grain_fill", "maturity"),
#'     thermal_end = c(50, 150, 200, 250, 300)),
#'   thermal = list(tbase = 10, tupper = 30),
#'   metadata = list(max_cycle_days = 120),
#'   source = "synthetic teaching profile")
#' heat <- climaterisk_hazard(
#'   "flowering heat", "heat", threshold = 36, duration = 2,
#'   vulnerability = list(flowering = 1), hazard_id = "heat_flowering")
#' dry <- climaterisk_hazard(
#'   "vegetative dry spell", "dry_spell", threshold = 1,
#'   duration = 7, vulnerability = list(vegetative = 1),
#'   hazard_id = "dry_vegetative")
#' sw <- climaterisk_sowing(
#'   w, crop, list(heat, dry),
#'   c("01-15", "02-01", "02-15", "03-01"),
#'   completion_min = 0.75, deadline = 120)
#' sw$window
climaterisk_sowing <- function(
  x,
  crop = NULL,
  hazards = NULL,
  sowing_dates = NULL,
  constraints = NULL,
  objectives = NULL,
  completion_min = NULL,
  pareto = TRUE,
  weights = NULL,
  uncertainty = NULL,
  backend = "auto",
  ...
) {
  if(!is.null(uncertainty) && !is.list(uncertainty)) .acr_abort("{.arg uncertainty} must be NULL or a list specification.")

  plan <- NULL
  if (.acr_is_plan(x)) {
    plan <- x; weather <- plan@weather
    if (is.null(crop)) crop <- plan@crop
    if (is.null(hazards)) hazards <- plan@hazards
    if (is.null(sowing_dates)) sowing_dates <- plan@sowing_dates
    weather <- .acr_subset_weather(weather, locations=plan@locations, years=plan@years_members, context="AcrPlan")
  } else if (inherits(x, "acr_weather")) weather <- x
  else .acr_abort("{.arg x} must be an acr_weather or AcrPlan.")
  if (!.acr_is_crop(crop)) .acr_abort("A valid AcrCrop is required.")
  if (is.null(hazards)) hazards <- list()
  if (!is.list(hazards) || (length(hazards) && any(!vapply(hazards, .acr_is_hazard, logical(1))))) .acr_abort("{.arg hazards} must be a list of AcrHazard objects.")
  if (is.null(sowing_dates) || length(sowing_dates) < 2L) .acr_abort("At least two candidate {.arg sowing_dates} are required.")
  backend <- .acr_match_arg(backend, c("auto","native"), "backend")
  if (!is.null(completion_min) && (!is.numeric(completion_min) || length(completion_min)!=1L || !is.finite(completion_min) || completion_min < 0 || completion_min > 1)) .acr_abort("{.arg completion_min} must be NULL or lie in [0,1].")
  dots <- list(...)
  allowed_dots <- c("deadline","fatal_hazards","balance","soil","balance_args")
  unknown_dots <- setdiff(names(dots), allowed_dots)
  if (length(unknown_dots)) .acr_abort("Unknown arguments in ...: {paste(unknown_dots, collapse=', ')}.")
  if (!is.null(dots$balance_args) && !is.list(dots$balance_args)) .acr_abort("{.arg balance_args} supplied through ... must be a list.")

  completion <- climaterisk_completion(weather, crop, sowing_dates,
    deadline = dots$deadline, fatal_hazards = dots$fatal_hazards)
  cand_cols <- intersect(c(".site_id","sowing_key","crop_id","cultivar","n","probability","se","mc_se","lower","upper","status"), names(completion$summary))
  candidates <- completion$summary[, cand_cols, drop=FALSE]
  if ("se" %in% names(candidates)) names(candidates)[names(candidates)=="se"] <- "completion_se"
  if ("mc_se" %in% names(candidates)) names(candidates)[names(candidates)=="mc_se"] <- "completion_mc_se"
  if ("status" %in% names(candidates)) names(candidates)[names(candidates)=="status"] <- "completion_status"
  names(candidates)[names(candidates)=="probability"] <- "completion_probability"
  names(candidates)[names(candidates)=="lower"] <- "completion_lower"
  names(candidates)[names(candidates)=="upper"] <- "completion_upper"
  n_candidate_by_site <- tapply(candidates$sowing_key, candidates$.site_id, function(z) length(unique(z)))
  if (any(n_candidate_by_site < 2L)) .acr_abort("At least two distinct evaluable sowing candidates are required at every site.")

  stage <- completion$stage
  risk_rows <- list(); stage_risk <- list(); event_objects <- list(); kr <- 0L
  balance <- dots$balance
  for (h in hazards) {
    source <- weather
    if (h@type %in% c("water_deficit","water_excess")) {
      if (is.null(balance)) {
        if (is.null(dots$soil)) .acr_abort("Water-balance hazards in climaterisk_sowing() require either ...$balance or ...$soil.")
        bargs <- dots$balance_args; if (is.null(bargs)) bargs <- list()
        balance <- do.call(climaterisk_balance, c(list(x=weather, crop=crop, soil=dots$soil), bargs))
      }
      if (!inherits(balance,"acr_balance")) .acr_abort("{.arg balance} supplied through ... must inherit from acr_balance.")
      source <- balance
    }
    hstage <- .acr_filter_stage_for_hazard(stage, h)
    ev <- climaterisk_extremes(source, h, crop=crop, stages=hstage)
    event_objects[[h@hazard_id]] <- ev
    pr <- .acr_sowing_event_probability(ev, expected_stage_ids = unique(hstage$stages$stage_id))
    if (!nrow(pr)) .acr_abort("Hazard {.val {h@hazard_id}} has no valid complete stage exposures for the requested sowing candidates.")
    pr$hazard_id <- h@hazard_id; kr <- kr + 1L; risk_rows[[kr]] <- pr
    ev_stage <- ev
    if (nrow(ev_stage$exposure)) ev_stage$exposure$sowing_key <- format(ev_stage$exposure$sowing_date, "%m-%d")
    if (nrow(ev_stage$events)) ev_stage$events$sowing_key <- format(ev_stage$events$sowing_date, "%m-%d")
    sr <- tryCatch(climaterisk_probability(ev_stage, group_by=c("hazard_id","stage_id",".site_id","sowing_key"), min_n=1L), error=function(e) NULL)
    if (!is.null(sr)) stage_risk[[h@hazard_id]] <- sr
  }
  risk_long <- if (length(risk_rows)) tibble::as_tibble(do.call(rbind,risk_rows)) else tibble::tibble(.site_id=character(),sowing_key=character(),n=integer(),events=integer(),probability=double(),lower=double(),upper=double(),hazard_id=character())
  candidates <- .acr_widen_risk(risk_long, candidates)
  metric_names <- c("completion_probability", .acr_risk_metric_cols(names(candidates)))

  cons <- .acr_normalize_constraints(constraints, metric_names)
  if (!is.null(completion_min)) cons <- rbind(cons, data.frame(metric="completion_probability",operator=">=",value=completion_min))
  candidates$is_feasible <- TRUE
  if (nrow(cons)) for (i in seq_len(nrow(cons))) candidates$is_feasible <- candidates$is_feasible & !is.na(candidates[[cons$metric[i]]]) & .acr_apply_constraint(candidates[[cons$metric[i]]], cons$operator[i], cons$value[i])

  obj <- .acr_normalize_objectives(metric_names, objectives)
  candidates$evaluable <- stats::complete.cases(candidates[, names(obj), drop=FALSE])
  candidates$is_feasible <- candidates$is_feasible & candidates$evaluable
  group <- candidates$.site_id
  candidates$pareto <- if (isTRUE(pareto)) .acr_pareto_rows(candidates, obj, candidates$is_feasible) else NA
  candidates$utility <- .acr_weighted_utility(candidates, obj, weights, group, eligible = candidates$is_feasible)
  candidates$utility_rank <- if (is.null(weights)) NA_integer_ else ave(-candidates$utility, candidates$.site_id, FUN=function(v) rank(v, na.last="keep", ties.method="min"))

  window_rows <- lapply(split(seq_len(nrow(candidates)), candidates$.site_id), function(ii) {
    z <- candidates[ii,,drop=FALSE]; z <- z[order(z$sowing_key),,drop=FALSE]
    f <- z[z$is_feasible,,drop=FALSE]
    p <- z[z$pareto %in% TRUE,,drop=FALSE]
    tibble::tibble(.site_id=z$.site_id[1], crop_id=crop@crop_id, cultivar=crop@cultivar,
      n_candidates=nrow(z), n_evaluable=sum(z$evaluable), evaluable_fraction=sum(z$evaluable)/nrow(z),
      n_feasible=nrow(f), feasible_fraction=if(sum(z$evaluable)>0L) nrow(f)/sum(z$evaluable) else NA_real_, n_pareto=nrow(p),
      feasible_dates=if(nrow(f)) paste(f$sowing_key,collapse=";") else NA_character_,
      pareto_dates=if(nrow(p)) paste(p$sowing_key,collapse=";") else NA_character_)
  })
  window <- tibble::as_tibble(do.call(rbind,window_rows))

  .acr_new_s3("acr_sowing",
    candidates=tibble::as_tibble(candidates), risk_matrix=risk_long,
    stage_risk=stage_risk, completion=completion, events=event_objects,
    constraints=tibble::as_tibble(cons), objectives=obj, pareto_enabled=isTRUE(pareto),
    weights=weights, utility_method=if(is.null(weights)) NULL else "within_site_minmax_weighted_desirability",
    window=window, crop_id=crop@crop_id, cultivar=crop@cultivar,
    uncertainty=NULL,
    uncertainty_spec=uncertainty,
    provenance=.acr_provenance("climaterisk_sowing",weather$hash,list(crop_id=crop@crop_id,backend=backend))
  )
}

#' @exportS3Method
print.acr_sowing <- function(x, ...) .acr_compact_print(x,"acr_sowing",c(
  paste0("crop: ",x$crop_id),paste0("candidate rows: ",nrow(x$candidates)),
  paste0("feasible: ",sum(x$candidates$is_feasible,na.rm=TRUE)),
  paste0("Pareto efficient: ",sum(x$candidates$pareto %in% TRUE,na.rm=TRUE))))
#' @exportS3Method
summary.acr_sowing <- function(object, ...) object$window
#' @exportS3Method
as.data.frame.acr_sowing <- function(x,row.names=NULL,optional=FALSE,...) as.data.frame(x$candidates,row.names=row.names,optional=optional)
