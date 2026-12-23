.acr_completion_deadline <- function(sowing_date, deadline, crop) {
  if (is.null(deadline)) {
    max_days <- crop@metadata$max_cycle_days
    if (is.null(max_days)) max_days <- 365L
    if (!is.numeric(max_days) || length(max_days) != 1L || !is.finite(max_days) || max_days < 1) {
      .acr_abort("Crop metadata 'max_cycle_days' must be one positive finite number when supplied.")
    }
    return(as.Date(sowing_date) + as.integer(max_days))
  }
  if (inherits(deadline, "Date")) {
    if (length(deadline) == 1L) out <- rep(deadline, length(sowing_date))
    else if (length(deadline) == length(sowing_date)) out <- deadline
    else .acr_abort("{.arg deadline} as Date must be scalar or match the number of sowing cases.")
    if (any(out < sowing_date)) .acr_abort("Date {.arg deadline} cannot precede its sowing date.")
    return(out)
  }
  if (is.numeric(deadline)) {
    if (length(deadline) != 1L || !is.finite(deadline) || deadline < 1) {
      .acr_abort("Numeric {.arg deadline} must be one positive finite number of days after sowing.")
    }
    return(as.Date(sowing_date) + as.integer(deadline))
  }
  if (is.character(deadline) && length(deadline) == 1L && grepl("^[0-1][0-9]-[0-3][0-9]$", deadline)) {
    out <- as.Date(paste0(.acr_year(sowing_date), "-", deadline))
    before <- out < sowing_date
    if (any(before, na.rm = TRUE)) {
      out[before] <- as.Date(paste0(.acr_year(sowing_date[before]) + 1L, "-", deadline))
    }
    return(out)
  }
  .acr_abort("{.arg deadline} must be NULL, a Date, an MM-DD string, or positive days after sowing.")
}

.acr_completion_interval <- function(k, n, conf, method) {
  if (!n) return(c(NA_real_, NA_real_))
  if (method == "wilson") return(as.numeric(.acr_wilson(k, n, conf)[1, ]))
  a <- 1 + k; b <- 1 + n - k; alpha <- (1 - conf) / 2
  c(stats::qbeta(alpha, a, b), stats::qbeta(1 - alpha, a, b))
}

.acr_filter_stage_for_hazard <- function(stage, hazard) {
  if (!inherits(stage, "acr_stage") || !.acr_is_hazard(hazard)) return(stage)
  vuln <- hazard@vulnerability
  if (!length(vuln) || is.null(names(vuln)) || !any(nzchar(names(vuln)))) return(stage)
  ids <- intersect(names(vuln), unique(stage$stages$stage_id))
  if (!length(ids)) return(stage)
  out <- stage
  out$stages <- stage$stages[stage$stages$stage_id %in% ids, , drop = FALSE]
  out
}

#' Estimate probability of completing a crop cycle
#'
#' Evaluates whether thermal maturity is reached before an explicit or derived
#' deadline. Weather records that end before the deadline are treated as
#' censored rather than as biological failures.
#'
#' @param x `acr_weather` input.
#' @param crop `AcrCrop` specification.
#' @param sowing_dates Candidate sowing dates, ISO dates, or `MM-DD` strings.
#' @param deadline `NULL`, a Date, an `MM-DD` string, or a positive number of
#'   days after sowing. With `NULL`, `crop@metadata$max_cycle_days` is used when
#'   available, otherwise 365 days, and the choice is recorded.
#' @param fatal_hazards Optional list of `AcrHazard` objects. Any detected event
#'   before the biological cycle terminates (maturity when completed, otherwise the deadline) can be treated as an independent failure mechanism.
#' @param by Replicate identifier. The current version implements historical `year`.
#' @param conf Interval level.
#' @param interval `wilson` or `beta` interval for completion probability.
#' @param ... Reserved for later completion-engine extensions in the current version.
#' @return An S3 `acr_completion` object.
#' @export
#' @seealso [climaterisk_crop()], [climaterisk_sowing()], [climaterisk_compare()]
#'   Extended executable examples are installed in
#'   `inst/examples/climaterisk_completion.R`.
#' @references
#'
#'   McMaster, G. S. and Wilhelm, W. W. (1997). Growing degree-days:
#'   one equation, two interpretations. Agricultural and Forest
#'   Meteorology, 87(4), 291-300.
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
#' comp <- climaterisk_completion(w, crop, c("02-01", "03-01"),
#'                                deadline = 120)
#' summary(comp)
climaterisk_completion <- function(
  x,
  crop,
  sowing_dates,
  deadline = NULL,
  fatal_hazards = NULL,
  by = c("year", "member"),
  conf = 0.95,
  interval = c("wilson", "beta"),
  ...
) {
  if (!inherits(x, "acr_weather")) .acr_abort("{.arg x} must inherit from 'acr_weather'.")
  if (!.acr_is_crop(crop)) .acr_abort("{.arg crop} must be an AcrCrop.")
  by <- .acr_match_arg(by, c("year", "member"), "by")
  if (by == "member") .acr_abort("Direct by='member' inside one completion object is not implemented; climaterisk_scenario() handles ensemble members as separate weather objects.")
  interval <- .acr_match_arg(interval, c("wilson", "beta"), "interval")
  if (!is.numeric(conf) || length(conf) != 1L || !is.finite(conf) || conf <= 0 || conf >= 1) .acr_abort("{.arg conf} must lie in (0,1).")
  if (is.null(fatal_hazards)) fatal_hazards <- list()
  if (!is.list(fatal_hazards) || (length(fatal_hazards) && any(!vapply(fatal_hazards, .acr_is_hazard, logical(1))))) {
    .acr_abort("{.arg fatal_hazards} must be NULL or a list of AcrHazard objects.")
  }

  if (length(list(...))) .acr_abort("Additional completion-engine arguments are reserved in the current version; {.arg ...} must be empty.")
  if (length(fatal_hazards)) {
    unavailable <- vapply(fatal_hazards, function(h) !h@variable %in% names(x$data), logical(1))
    if (any(unavailable)) .acr_abort("Fatal hazards in the current version must be directly evaluable from weather data. Water-balance terminal hazards are not yet supported by climaterisk_completion().")
  }

  stage <- climaterisk_stage(x, crop, sowing_dates, allow_incomplete = TRUE, return_daily = FALSE)
  mat_id <- crop@stages$stage_id[nrow(crop@stages)]
  mat <- stage$stages[stage$stages$stage_id == mat_id, , drop = FALSE]
  if (!nrow(mat)) .acr_abort("The maturity stage could not be represented in the phenology result.")
  mat$maturity_date <- ifelse(mat$achieved, as.character(mat$stage_end), NA_character_)
  mat$maturity_date <- as.Date(mat$maturity_date)
  mat$deadline_date <- .acr_completion_deadline(mat$sowing_date, deadline, crop)
  mat$sowing_key <- format(mat$sowing_date, "%m-%d")
  mat$year <- .acr_year(mat$sowing_date)

  weather_end <- tapply(x$data$.date, x$data$.site_id, max)
  mat$weather_end <- as.Date(unname(weather_end[mat$.site_id]), origin = "1970-01-01")
  mat$deadline_observed <- mat$weather_end >= mat$deadline_date
  mat$thermal_complete <- mat$achieved & !is.na(mat$maturity_date)
  mat$deadline_met <- mat$thermal_complete & mat$maturity_date <= mat$deadline_date
  mat$fatal_event <- FALSE
  mat$fatal_hazard_id <- NA_character_

  fatal_event_objects <- list()
  if (length(fatal_hazards)) {
    for (h in fatal_hazards) {
      hstage <- .acr_filter_stage_for_hazard(stage, h)
      ev <- climaterisk_extremes(x, h, crop = crop, stages = hstage)
      fatal_event_objects[[h@hazard_id]] <- ev
      if (!nrow(ev$events)) next
      for (i in seq_len(nrow(mat))) {
        terminal_end <- if (mat$deadline_met[i]) mat$maturity_date[i] else mat$deadline_date[i]
        ee <- ev$events[
          ev$events$.site_id == mat$.site_id[i] &
          ev$events$sowing_id == mat$sowing_id[i] &
          ev$events$event_start <= terminal_end, , drop = FALSE]
        if (nrow(ee)) {
          mat$fatal_event[i] <- TRUE
          previous <- if (is.na(mat$fatal_hazard_id[i]) || !nzchar(mat$fatal_hazard_id[i])) character() else strsplit(mat$fatal_hazard_id[i], ";", fixed = TRUE)[[1]]
          mat$fatal_hazard_id[i] <- paste(sort(unique(c(previous, ee$hazard_id))), collapse = ";")
        }
      }
    }
  }

  mat$valid_exposure <- mat$deadline_met | mat$deadline_observed | mat$fatal_event
  mat$complete <- mat$valid_exposure & mat$deadline_met & !mat$fatal_event
  mat$failure_reason <- as.character(ifelse(!mat$valid_exposure, "censored_weather_end",
    ifelse(mat$fatal_event, "fatal_hazard",
      ifelse(!mat$thermal_complete, "thermal_incompletion",
        ifelse(!mat$deadline_met, "maturity_after_deadline", "completed")))))

  mat$days_to_maturity <- as.integer(mat$maturity_date - mat$sowing_date)

  rep_cols <- c(".site_id", "sowing_id", "sowing_date", "sowing_key", "year",
    "maturity_date", "deadline_date", "weather_end", "thermal_complete",
    "deadline_observed", "deadline_met", "fatal_event", "fatal_hazard_id",
    "valid_exposure", "complete", "failure_reason", "days_to_maturity", "final_tt")
  replicates <- tibble::as_tibble(mat[, rep_cols, drop = FALSE])
  names(replicates)[names(replicates) == "final_tt"] <- "max_observed_tt"

  valid <- replicates[replicates$valid_exposure, , drop = FALSE]
  if (!nrow(valid)) .acr_abort("No valid complete or fully observed exposures remain for completion probability.")
  key <- interaction(valid[c(".site_id", "sowing_key")], drop = TRUE, lex.order = TRUE)
  sp <- split(seq_len(nrow(valid)), key)
  rows <- vector("list", length(sp)); j <- 0L
  for (ii in sp) {
    zz <- valid[ii, , drop = FALSE]
    n <- nrow(zz); k <- sum(zz$complete)
    ci <- .acr_completion_interval(k, n, conf, interval)
    j <- j + 1L
    rows[[j]] <- tibble::tibble(
      .site_id = zz$.site_id[1], sowing_key = zz$sowing_key[1],
      crop_id = crop@crop_id, cultivar = crop@cultivar,
      n = n, completed = k, probability = k / n,
      estimate = if (interval == "beta") (k + 1) / (n + 2) else k / n,
      se = sqrt((k/n) * (1 - k/n) / n), mc_se = NA_real_,
      lower = ci[1], upper = ci[2], conf = conf, interval_method = interval,
      status = .acr_prob_status(k, n, 10L),
      median_days_to_maturity = if (all(is.na(zz$days_to_maturity))) NA_real_ else stats::median(zz$days_to_maturity, na.rm = TRUE)
    )
  }
  summary <- tibble::as_tibble(do.call(rbind, rows))
  failure <- as.data.frame(table(replicates$.site_id, replicates$sowing_key, replicates$failure_reason), stringsAsFactors = FALSE)
  names(failure) <- c(".site_id", "sowing_key", "failure_reason", "n")
  failure <- tibble::as_tibble(failure[failure$n > 0, , drop = FALSE])

  .acr_new_s3("acr_completion",
    replicates = replicates,
    summary = summary,
    maturity_distribution = replicates[replicates$complete, c(".site_id", "sowing_key", "year", "maturity_date"), drop = FALSE],
    failure_reasons = failure,
    crop_id = crop@crop_id,
    cultivar = crop@cultivar,
    stage = stage,
    fatal_events = fatal_event_objects,
    definitions = list(deadline = deadline, default_deadline_days = if (is.null(deadline)) if (is.null(crop@metadata$max_cycle_days)) 365L else crop@metadata$max_cycle_days else NA, interval = interval, conf = conf),
    provenance = .acr_provenance("climaterisk_completion", x$hash, list(crop_id = crop@crop_id))
  )
}

#' @exportS3Method
print.acr_completion <- function(x, ...) .acr_compact_print(x, "acr_completion", c(
  paste0("crop: ", x$crop_id), paste0("candidate/site summaries: ", nrow(x$summary)),
  paste0("valid exposures: ", sum(x$replicates$valid_exposure)),
  paste0("completed: ", sum(x$replicates$complete, na.rm = TRUE))))
#' @exportS3Method
summary.acr_completion <- function(object, ...) object$summary
#' @exportS3Method
as.data.frame.acr_completion <- function(x, row.names = NULL, optional = FALSE, ...) as.data.frame(x$summary, row.names = row.names, optional = optional)
