.acr_expand_sowing_dates <- function(sowing_date, weather_dates) {
  if (inherits(sowing_date, "Date")) return(sort(unique(sowing_date)))
  if (is.character(sowing_date)) {
    mmdd <- grepl("^[0-1][0-9]-[0-3][0-9]$", sowing_date)
    if (all(mmdd)) {
      yrs <- sort(unique(.acr_year(weather_dates))); out <- as.Date(character())
      for (s in sowing_date) out <- c(out, suppressWarnings(as.Date(paste0(yrs, "-", s))))
      return(sort(unique(out[!is.na(out)])))
    }
    out <- suppressWarnings(as.Date(sowing_date))
    if (anyNA(out)) .acr_abort("Character sowing dates must be ISO dates or MM-DD strings.")
    return(sort(unique(out)))
  }
  .acr_abort("{.arg sowing_date} must be Date or character.")
}

#' Derive crop phenological stages from thermal time
#'
#' @param x `acr_weather` input.
#' @param crop `AcrCrop` specification.
#' @param sowing_date Date(s), ISO date strings, or `MM-DD` strings expanded across years.
#' @param method `auto`, `thermal_time`, or `external`. `external` imports already-generated crop-model outputs.
#' @param external For `method='external'`, a data frame/Python object or list with `model`, `data`/`path`, optional `mapping`, and `stage_map`. Supported model labels are `canonical`, `rwofost`, `apsim`, `dssat`, `pcse`, and `aquacrop`.
#' @param allow_incomplete Retain incomplete cycles.
#' @param return_daily Return daily thermal trajectory.
#' @param ... Reserved.
#' @return An `acr_stage` object.
#' @export
#' @seealso [climaterisk_crop()], [climaterisk_extremes()]
#'   Extended executable examples are installed in
#'   `inst/examples/climaterisk_stage.R`.
#' @references
#'
#'   McMaster, G. S. and Wilhelm, W. W. (1997). Growing degree-days:
#'   one equation, two interpretations. Agricultural and Forest
#'   Meteorology, 87(4), 291-300.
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
#' ph <- climaterisk_stage(w, crop, as.Date("2022-02-01"),
#'                         method = "thermal_time")
#' summary(ph)
climaterisk_stage <- function(
  x,
  crop,
  sowing_date,
  method = c("auto", "thermal_time", "thermal_photoperiod", "external"),
  external = NULL,
  allow_incomplete = TRUE,
  return_daily = FALSE,
  ...
) {
  if (!inherits(x, "acr_weather")) .acr_abort("{.arg x} must inherit from 'acr_weather'.")
  if (!.acr_is_crop(crop)) .acr_abort("{.arg crop} must be an AcrCrop.")
  method <- .acr_match_arg(method, c("auto", "thermal_time", "thermal_photoperiod", "external"), "method")
  if (method == "auto") method <- if (is.null(external)) "thermal_time" else "external"
  if (method == "thermal_photoperiod") .acr_abort("Method 'thermal_photoperiod' remains reserved in the current version.")
  if (method == "external") {
    if (is.null(external)) .acr_abort("method='external' requires {.arg external}.")
    imp <- .acr_cropmodel_import(external, crop, sowing_date, x, allow_incomplete=allow_incomplete)
    return(.acr_new_s3("acr_stage", stages=imp$stages, daily=if(isTRUE(return_daily)) imp$daily else NULL,
      completion=imp$completion, phenology_tier="C_crop_model", crop_id=crop@crop_id, cultivar=crop@cultivar,
      diagnostics=list(method="external", model=imp$model, source=imp$source, mapping=imp$mapping, stage_map=imp$stage_map, model_versions=imp$model_versions, external_hash=imp$external_hash, units=imp$units, imported_state_variables=setdiff(names(imp$daily), c(".site_id","sowing_id","sowing_date",".date","external_stage","stage_id","development_index")), metadata=imp$metadata),
      provenance=.acr_provenance("climaterisk_stage", x$hash, list(phenology_tier="C_crop_model", model=imp$model, external_hash=imp$external_hash))))
  }
  if (!is.null(external)) .acr_abort("{.arg external} is only used with method='external' (or method='auto').")
  d <- x$data; .acr_required_cols(d, c("tmin", "tmax"), "thermal phenology")
  if (anyDuplicated(paste(d$.site_id, d$.date))) .acr_abort("Thermal phenology requires one record per site/date; resolve duplicates explicitly after QC.")
  for (site in unique(d$.site_id)) {
    gaps <- .acr_date_gaps(d$.date[d$.site_id == site], x$time$calendar)
    if (any(gaps != 1L)) .acr_abort("Thermal phenology requires a continuous daily series at site {.val {site}}. Resolve date gaps before stage calculation.")
  }
  starts <- .acr_expand_sowing_dates(sowing_date, d$.date)
  st <- crop@stages; tbase <- crop@thermal$tbase; tupper <- crop@thermal$tupper
  if (is.null(tbase)) tbase <- 0; if (is.null(tupper)) tupper <- Inf
  maturity_tt <- max(st$thermal_end)
  stage_rows <- list(); daily_rows <- list(); ks <- 0L; kd <- 0L; sid <- 0L

  for (site in unique(d$.site_id)) {
    ds <- d[d$.site_id == site, , drop = FALSE]
    for (sow in starts) {
      if (!inherits(sow, "Date")) sow <- as.Date(sow, origin = "1970-01-01")
      if (sow < min(ds$.date) || sow > max(ds$.date)) next
      sid <- sid + 1L; sow_id <- paste0(site, "_", format(sow, "%Y%m%d"))
      z <- ds[ds$.date >= sow, , drop = FALSE]
      if (!nrow(z)) next
      gdd <- .acr_gdd(z$tmin, z$tmax, tbase, tupper)
      cum <- cumsum(ifelse(is.na(gdd), 0, gdd))
      valid <- cumsum(is.na(gdd)) == 0
      cum_valid <- ifelse(valid, cum, NA_real_)
      complete <- any(cum_valid >= maturity_tt, na.rm = TRUE)
      if (!complete && !isTRUE(allow_incomplete)) .acr_abort("Cycle did not complete for sowing date {sow} at site {site}.")

      previous_end_index <- 0L
      for (j in seq_len(nrow(st))) {
        b <- which(cum_valid >= st$thermal_end[j])[1L]
        a <- previous_end_index + 1L
        if (!length(b) || is.na(b) || a > nrow(z) || b < a) {
          stage_start_date <- as.Date(NA)
          stage_end_date <- as.Date(NA)
          interval_resolved <- FALSE
        } else {
          stage_start_date <- z$.date[a]
          stage_end_date <- z$.date[b]
          interval_resolved <- TRUE
        }
        ks <- ks + 1L
        stage_rows[[ks]] <- tibble::tibble(
          .site_id = site, sowing_id = sow_id, sowing_date = as.Date(sow),
          stage_id = st$stage_id[j], label = st$label[j], order = st$order[j],
          thermal_start = st$thermal_start[j], thermal_end = st$thermal_end[j],
          stage_start = stage_start_date, stage_end = stage_end_date,
          achieved = length(b) && !is.na(b), interval_resolved = interval_resolved,
          final_tt = if (all(is.na(cum_valid))) NA_real_ else max(cum_valid, na.rm = TRUE)
        )
        if (length(b) && !is.na(b)) previous_end_index <- b
      }
      if (isTRUE(return_daily)) {
        kd <- kd + 1L
        daily_rows[[kd]] <- tibble::tibble(.site_id = site, sowing_id = sow_id, sowing_date = as.Date(sow), .date = z$.date, gdd = gdd, thermal_time = cum_valid)
      }
    }
  }
  stages_out <- if (length(stage_rows)) do.call(rbind, stage_rows) else tibble::tibble()
  if (!nrow(stages_out)) .acr_abort("No sowing dates overlapped the weather period.")
  completion <- aggregate(achieved ~ .site_id + sowing_id + sowing_date, data = stages_out[stages_out$stage_id == st$stage_id[nrow(st)], ], FUN = all)
  names(completion)[names(completion) == "achieved"] <- "complete"
  .acr_new_s3("acr_stage", stages = tibble::as_tibble(stages_out), daily = if (length(daily_rows)) tibble::as_tibble(do.call(rbind, daily_rows)) else NULL,
              completion = tibble::as_tibble(completion), phenology_tier = "A_thermal_time",
              crop_id = crop@crop_id, cultivar = crop@cultivar,
              diagnostics = list(method = "thermal_time", tbase = tbase, tupper = tupper, maturity_tt = maturity_tt),
              provenance = .acr_provenance("climaterisk_stage", x$hash))
}

#' @exportS3Method
print.acr_stage <- function(x, ...) .acr_compact_print(x, "acr_stage", c(paste0("crop: ", x$crop_id), paste0("sowing cases: ", nrow(x$completion)), paste0("completed: ", sum(x$completion$complete)), paste0("tier: ", x$phenology_tier)))
#' @exportS3Method
summary.acr_stage <- function(object, ...) object$stages
#' @exportS3Method
as.data.frame.acr_stage <- function(x, row.names = NULL, optional = FALSE, ...) as.data.frame(x$stages, row.names = row.names, optional = optional)
