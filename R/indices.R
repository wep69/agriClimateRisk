.acr_index_registry <- function() {
  tibble::tribble(
    ~index, ~description, ~required, ~unit, ~daily_fun, ~aggregate,
    "gdd", "Growing degree days", "tmin,tmax", "degC day", "gdd", "sum",
    "tmean", "Daily mean temperature", "tmin,tmax", "degC", "tmean", "mean",
    "precip_total", "Precipitation total", "precip", "mm", "identity_precip", "sum",
    "rain_days", "Days with precipitation at or above threshold", "precip", "day", "rain_day", "sum",
    "tmin_mean", "Mean minimum temperature", "tmin", "degC", "identity_tmin", "mean",
    "tmax_mean", "Mean maximum temperature", "tmax", "degC", "identity_tmax", "mean"
  )
}

.acr_gdd <- function(tmin, tmax, tbase = 0, tupper = Inf) {
  if (!is.numeric(tbase) || length(tbase) != 1L || !is.finite(tbase)) .acr_abort("GDD tbase must be one finite number.")
  if (!is.numeric(tupper) || length(tupper) != 1L || is.na(tupper) || tupper <= tbase) .acr_abort("GDD tupper must be greater than tbase.")
  if (is.finite(tupper)) {
    tmin2 <- pmin(tmin, tupper); tmax2 <- pmin(tmax, tupper)
  } else { tmin2 <- tmin; tmax2 <- tmax }
  pmax(0, (tmin2 + tmax2)/2 - tbase)
}

.acr_daily_index <- function(d, index, method) {
  gdd_m <- method$gdd
  if (is.null(gdd_m)) gdd_m <- list()
  tbase <- if (is.null(gdd_m$tbase)) 0 else gdd_m$tbase
  tupper <- if (is.null(gdd_m$tupper)) Inf else gdd_m$tupper
  rain_m <- method$rain_days
  if (is.null(rain_m)) rain_m <- list()
  rain_threshold <- if (is.null(rain_m$threshold)) 1 else rain_m$threshold
  switch(index,
    gdd = .acr_gdd(d$tmin, d$tmax, tbase, tupper),
    tmean = (d$tmin + d$tmax)/2,
    precip_total = d$precip,
    rain_days = as.numeric(d$precip >= rain_threshold),
    tmin_mean = d$tmin,
    tmax_mean = d$tmax,
    .acr_abort("Unknown index {.val {index}}.")
  )
}

.acr_agg_one <- function(v, fun, na_policy) {
  if (na_policy == "propagate" && anyNA(v)) return(NA_real_)
  if (na_policy == "threshold" && mean(is.na(v)) > 0.1) return(NA_real_)
  if (all(is.na(v))) return(NA_real_)
  if (fun == "sum") sum(v, na.rm = TRUE) else mean(v, na.rm = TRUE)
}

#' Compute growing degree days and basic weather indices
#'
#' @param x `acr_weather` or `acr_qc` object.
#' @param indices Registered indices: `gdd`, `tmean`, `precip_total`, `rain_days`, `tmin_mean`, `tmax_mean`.
#' @param crop Optional `AcrCrop`; supplies default thermal parameters to GDD.
#' @param stage Optional `acr_stage` for stage aggregation.
#' @param by Aggregation unit: day, stage, season, or year.
#' @param method Named method settings. For GDD use `list(gdd=list(tbase=10,tupper=35))`.
#' @param backend `auto` or `native` in 0.7.0.
#' @param na_policy Missing-data aggregation policy.
#' @param ... Reserved.
#' @return An `acr_index` object.
#' @usage
#' climaterisk_indices(
#'   x,
#'   indices = c("gdd"),
#'   crop = NULL,
#'   stage = NULL,
#'   by = c("day", "stage", "season", "year"),
#'   method = list(),
#'   backend = c("auto", "native", "chillR", "SPEI", "climatrends"),
#'   na_policy = c("propagate", "threshold", "omit"),
#'   ...
#' )
#' @export
#' @seealso [climaterisk_weather()], [climaterisk_crop()]
#'   Extended executable examples are installed in
#'   `inst/examples/climaterisk_indices.R`.
#' @references
#'
#'   McMaster, G. S. and Wilhelm, W. W. (1997). Growing degree-days:
#'   one equation, two interpretations. Agricultural and Forest
#'   Meteorology, 87(4), 291-300.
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
#' crop <- climaterisk_crop(
#'   "maize", "demo",
#'   stages = data.frame(
#'     stage_id = c("emergence", "vegetative", "flowering",
#'                  "grain_fill", "maturity"),
#'     thermal_end = c(50, 150, 200, 250, 300)),
#'   thermal = list(tbase = 10, tupper = 30),
#'   metadata = list(max_cycle_days = 120),
#'   source = "synthetic teaching profile")
#' idx <- climaterisk_indices(w, "gdd", crop = crop, by = "year")
#' as.data.frame(idx)
climaterisk_indices <- function(
  x,
  indices = c("gdd"),
  crop = NULL,
  stage = NULL,
  by = c("day", "stage", "season", "year"),
  method = list(),
  backend = c("auto", "native", "chillR", "SPEI", "climatrends"),
  na_policy = c("propagate", "threshold", "omit"),
  ...
) {
  by <- .acr_match_arg(by, c("day", "stage", "season", "year"), "by")
  if (by == "season") .acr_abort("The current version does not infer season boundaries. Use by = 'year' or by = 'stage'; explicit crop-season definitions are added in a later decision layer.")
  backend <- .acr_match_arg(backend, c("auto", "native", "chillR", "SPEI", "climatrends"), "backend")
  na_policy <- .acr_match_arg(na_policy, c("propagate", "threshold", "omit"), "na_policy")
  if (!is.list(method)) .acr_abort("{.arg method} must be a list.")
  indices <- unique(indices)
  if (!backend %in% c("auto", "native")) .acr_abort("Backend {.val {backend}} is registered for later integration but not implemented in 0.7.0.")
  w <- if (inherits(x, "acr_weather")) x else if (inherits(x, "acr_qc")) {
    if (!is.null(x$repaired)) x$repaired else .acr_new_s3("acr_weather", data = x$data, raw = NULL, schema = tibble::tibble(canonical = intersect(c("tmin","tmax","precip","tmean","rh","rhmin","rhmax","ea","wind","radiation"), names(x$data))), units = character(), time = list(), space = list(), provenance = x$provenance, hash = .acr_hash(x$data))
  } else .acr_abort("{.arg x} must be an acr_weather or acr_qc object.")
  d <- w$data
  if (anyDuplicated(paste(d$.site_id, d$.date))) .acr_abort("Weather contains duplicated site/date records. Resolve them explicitly after climaterisk_qc() before computing indices.")
  reg <- .acr_index_registry()
  bad <- setdiff(indices, reg$index); if (length(bad)) .acr_abort("Unknown indices: {paste(bad, collapse = ', ')}.")
  if (!is.null(crop)) {
    if (!.acr_is_crop(crop)) .acr_abort("{.arg crop} must be an AcrCrop.")
    if (is.null(method$gdd)) method$gdd <- list()
    if (is.null(method$gdd$tbase) && !is.null(crop@thermal$tbase)) method$gdd$tbase <- crop@thermal$tbase
    if (is.null(method$gdd$tupper) && !is.null(crop@thermal$tupper)) method$gdd$tupper <- crop@thermal$tupper
  }
  for (idx in indices) {
    req <- strsplit(reg$required[reg$index == idx], ",", fixed = TRUE)[[1]]
    .acr_required_cols(d, req, paste0("index '", idx, "'"))
  }

  daily <- do.call(rbind, lapply(indices, function(idx) {
    tibble::tibble(.site_id = d$.site_id, .date = d$.date, index = idx, value = .acr_daily_index(d, idx, method), unit = reg$unit[reg$index == idx])
  }))

  if (by == "day") values <- daily
  else if (by == "year") {
    daily$.year <- .acr_year(daily$.date)
    spl <- split(seq_len(nrow(daily)), interaction(daily$.site_id, daily$index, daily$.year, drop = TRUE))
    values <- do.call(rbind, lapply(spl, function(ii) {
      idx <- daily$index[ii[1]]; agg <- reg$aggregate[reg$index == idx]
      tibble::tibble(.site_id = daily$.site_id[ii[1]], year = daily$.year[ii[1]], index = idx,
                     value = .acr_agg_one(daily$value[ii], agg, na_policy), unit = daily$unit[ii[1]], n_days = length(ii), n_missing = sum(is.na(daily$value[ii])))
    }))
  } else {
    if (is.null(stage) || !inherits(stage, "acr_stage")) .acr_abort("{.arg stage} must be an acr_stage object when by = 'stage'.")
    if (!is.null(stage$provenance$input_hash) && !is.null(w$hash) && !identical(stage$provenance$input_hash, w$hash)) .acr_abort("The supplied stage object was derived from a different weather object.")
    if (!is.null(crop) && !identical(stage$crop_id, crop@crop_id)) .acr_abort("The supplied stage object and crop specification have different crop IDs.")
    rows <- list(); k <- 0L
    for (j in seq_len(nrow(stage$stages))) {
      s <- stage$stages[j, ]
      if (is.na(s$stage_start) || is.na(s$stage_end)) next
      for (idx in indices) {
        ii <- which(daily$.site_id == s$.site_id & daily$index == idx & daily$.date >= s$stage_start & daily$.date <= s$stage_end)
        if (!length(ii)) next
        agg <- reg$aggregate[reg$index == idx]; k <- k + 1L
        rows[[k]] <- tibble::tibble(.site_id = s$.site_id, sowing_id = s$sowing_id, sowing_date = s$sowing_date,
          stage_id = s$stage_id, index = idx, value = .acr_agg_one(daily$value[ii], agg, na_policy), unit = daily$unit[ii[1]], n_days = length(ii), n_missing = sum(is.na(daily$value[ii])))
      }
    }
    values <- if (length(rows)) do.call(rbind, rows) else tibble::tibble()
  }
  defs <- reg[match(indices, reg$index), c("index", "description", "required", "unit", "aggregate")]
  .acr_new_s3("acr_index", values = tibble::as_tibble(values), daily = daily, definitions = defs,
              grouping = by, units = setNames(defs$unit, defs$index), backend = "native",
              diagnostics = list(na_policy = na_policy, method = method),
              provenance = .acr_provenance("climaterisk_indices", w$hash))
}

#' @exportS3Method
print.acr_index <- function(x, ...) .acr_compact_print(x, "acr_index", c(paste0("indices: ", paste(x$definitions$index, collapse = ", ")), paste0("grouping: ", x$grouping), paste0("rows: ", nrow(x$values))))
#' @exportS3Method
summary.acr_index <- function(object, ...) object$values
#' @exportS3Method
as.data.frame.acr_index <- function(x, row.names = NULL, optional = FALSE, ...) as.data.frame(x$values, row.names = row.names, optional = optional)
