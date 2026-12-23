#' Define an auditable agriClimateRisk analysis plan
#'
#' The current version can freeze weather, crop, hazard definitions, sowing dates,
#' backend policy, seed, uncertainty, and an optional `AcrScenarioSpec`.
#'
#' @param weather `acr_weather` object.
#' @param crop Optional `AcrCrop`.
#' @param hazards List of `AcrHazard` objects.
#' @param sowing_dates Optional dates or `MM-DD` strings.
#' @param locations Optional location subset.
#' @param years_members Optional year/member subset.
#' @param scenario Optional `AcrScenarioSpec` describing a climate-scenario analysis.
#' @param uncertainty Optional named list specifying a later `climaterisk_uncertainty()` call.
#' @param backend Backend policy: `auto`, `native`, `qmap`, or `xsdba`.
#' @param seed Optional reproducibility seed.
#' @param strict Strict plan validation.
#' @param metadata Additional metadata.
#' @return An S7 `AcrPlan` object.
#' @export
#' @seealso [AcrPlan()], [climaterisk_workflow()], [climaterisk_doctor()]
#'   Extended executable examples are installed in
#'   `inst/examples/climaterisk_plan.R`.
#' @references
#'
#'   Vaughan, D. et al. S7: an object oriented system
#'   successor to S3 and S4. R package. Specification objects only;
#'   result objects remain S3 for interoperability.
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
#' plan <- climaterisk_plan(w, crop, list(heat),
#'                          sowing_dates = c("01-15", "02-01"),
#'                          seed = 1)
#' plan
climaterisk_plan <- function(
  weather,
  crop = NULL,
  hazards = list(),
  sowing_dates = NULL,
  locations = NULL,
  years_members = NULL,
  scenario = NULL,
  uncertainty = NULL,
  backend = "auto",
  seed = NULL,
  strict = TRUE,
  metadata = list()
) {
  if (!inherits(weather, "acr_weather")) .acr_abort("{.arg weather} must inherit from 'acr_weather'.")
  if (!is.logical(strict) || length(strict) != 1L || is.na(strict)) .acr_abort("{.arg strict} must be one non-missing logical value.")
  if (!is.null(crop) && !.acr_is_crop(crop)) .acr_abort("{.arg crop} must be NULL or an AcrCrop.")
  if (!is.list(hazards)) .acr_abort("{.arg hazards} must be a list.")
  if (length(hazards) && any(!vapply(hazards, .acr_is_hazard, logical(1)))) .acr_abort("Every element of {.arg hazards} must be an AcrHazard.")
  if (!backend %in% c("auto", "native", "qmap", "xsdba")) .acr_abort("Version 1.0.0 supports backend = 'auto', 'native', 'qmap', or 'xsdba'.")
  if (!is.null(scenario) && !.acr_is_scenario_spec(scenario)) .acr_abort("{.arg scenario} must be NULL or an AcrScenarioSpec.")
  if (!is.null(uncertainty) && !is.list(uncertainty)) .acr_abort("{.arg uncertainty} must be NULL or a named/list uncertainty specification in version 1.0.0.")
  if (!is.null(sowing_dates)) invisible(.acr_expand_sowing_dates(sowing_dates, weather$data$.date))
  if (!is.null(seed)) {
    if (!is.numeric(seed) || length(seed) != 1L || !is.finite(seed) || seed < 0 || seed > .Machine$integer.max) .acr_abort("{.arg seed} must be a finite non-negative integer-compatible scalar.")
    seed <- as.integer(seed)
  }
  weather_vars <- weather$schema$canonical
  direct_weather <- c("tmin","tmax","tmean","precip","rh","rhmin","rhmax","ea","wind","wind_gust","radiation","leaf_wetness")
  for (h in hazards) {
    if (h@type %in% c("heat","frost","dry_spell","harvest_rain") && !h@variable %in% weather_vars) {
      .acr_abort("Hazard {.val {h@hazard_id}} requires weather variable {.val {h@variable}}, which is unavailable.")
    }
    if (h@type %in% c("disease_favorable","lodging_proxy")) {
      req <- unique(vapply(h@parameters$clauses,function(cl)as.character(cl$variable),character(1)))
      miss <- setdiff(req,weather_vars)
      if(length(miss)) .acr_abort("Multivariate hazard {.val {h@hazard_id}} requires unavailable weather variables: {paste(miss,collapse=', ')}.")
    }
    if (h@type %in% c("water_deficit","water_excess") && !h@variable %in% c("ks","depletion","drainage","surplus")) {
      .acr_abort("Water-balance hazard {.val {h@hazard_id}} must use a supported balance variable.")
    }
  }
  signature <- list(
    weather = weather$hash,
    crop = if (is.null(crop)) NULL else list(
      crop_id = crop@crop_id, name = crop@name, cultivar = crop@cultivar,
      stages = crop@stages, thermal = crop@thermal, photoperiod = crop@photoperiod,
      vernalization = crop@vernalization, chill = crop@chill, water = crop@water,
      vulnerability = crop@vulnerability, source = crop@source
    ),
    hazards = lapply(hazards, function(h) list(
      hazard_id = h@hazard_id, name = h@name, type = h@type, variable = h@variable,
      direction = h@direction, threshold = h@threshold, duration = h@duration,
      aggregation = h@aggregation, parameters = h@parameters,
      vulnerability = h@vulnerability, reference = h@reference
    )),
    sowing_dates = sowing_dates, locations = locations, years_members = years_members,
    backend = backend, seed = seed, strict = strict, uncertainty = uncertainty,
    scenario = if (is.null(scenario)) NULL else list(
      scenario_id = scenario@scenario_id, baseline_period = scenario@baseline_period,
      future_period = scenario@future_period, gcm = scenario@gcm,
      member = scenario@member, ssp = scenario@ssp, calendar = scenario@calendar,
      bias_adjustment = scenario@bias_adjustment,
      training_period = scenario@training_period,
      spatial_resolution = scenario@spatial_resolution
    )
  )
  meta <- metadata
  meta$plan_hash <- .acr_hash(signature)
  obj <- AcrPlan(weather=weather, crop=crop, hazards=hazards, sowing_dates=sowing_dates,
                 locations=locations, years_members=years_members, scenario=scenario,
                 uncertainty=uncertainty, backend=backend, seed=seed,
                 strict=as.logical(strict), metadata=meta)
  S7::validate(obj)
  obj
}
