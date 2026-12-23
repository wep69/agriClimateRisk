.acr_hazard_defaults <- function(type) {
  switch(type,
    heat = list(variable="tmax", direction="above", threshold=35, duration=2L, aggregation="degree_excess"),
    frost = list(variable="tmin", direction="below", threshold=2, duration=1L, aggregation="degree_deficit"),
    dry_spell = list(variable="precip", direction="below", threshold=1, duration=5L, aggregation="duration"),
    water_deficit = list(variable="ks", direction="below", threshold=1, duration=1L, aggregation="stress_deficit"),
    water_excess = list(variable="drainage", direction="above", threshold=0, duration=1L, aggregation="sum"),
    harvest_rain = list(variable="precip", direction="at_or_above", threshold=10, duration=1L, aggregation="sum"),
    disease_favorable = list(variable="multivariable", direction="at_or_above", threshold=0, duration=1L, aggregation="duration"),
    lodging_proxy = list(variable="multivariable", direction="at_or_above", threshold=0, duration=1L, aggregation="duration"),
    custom = list(variable="custom", direction="above", threshold=0, duration=1L, aggregation="sum")
  )
}

.acr_validate_clause <- function(x, i = NA_integer_) {
  if (!is.list(x)) .acr_abort("Each multivariate hazard clause must be a list.")
  req <- c("variable","direction")
  if (!all(req %in% names(x))) .acr_abort("Each multivariate hazard clause must contain variable and direction.")
  if (!.acr_scalar_chr(as.character(x$variable))) .acr_abort("Clause variable must be one non-empty string.")
  direction <- .acr_match_arg(as.character(x$direction), c("above","below","at_or_above","at_or_below","between"), "clause direction")
  if (direction == "between") {
    if (is.null(x$lower) || is.null(x$upper) || !is.numeric(x$lower) || !is.numeric(x$upper) || length(x$lower)!=1L || length(x$upper)!=1L || !is.finite(x$lower) || !is.finite(x$upper) || x$upper < x$lower) {
      .acr_abort("A between clause requires finite scalar lower <= upper.")
    }
  } else if (is.null(x$threshold) || !is.numeric(x$threshold) || length(x$threshold)!=1L || !is.finite(x$threshold)) {
    .acr_abort("A threshold clause requires one finite numeric threshold.")
  }
  invisible(TRUE)
}

#' Define a validated agroclimatic hazard
#'
#' Separates the scientific definition of a hazard from event detection. In
#' the current version, disease-favorable and lodging-proxy hazards are explicit
#' multivariate weather rules stored in `parameters$clauses`; they are not
#' interpreted as disease incidence or mechanistic lodging probability.
#'
#' @param name Human-readable hazard name.
#' @param type Hazard family: heat, frost, dry_spell, water_deficit,
#'   water_excess, harvest_rain, disease_favorable, lodging_proxy, or custom.
#' @param variable Primary standardized weather or water-balance variable. For
#'   multivariate hazards it is set to `multivariable`.
#' @param threshold Numeric threshold for scalar hazards. Multivariate hazards
#'   use clause-specific thresholds in `parameters$clauses`.
#' @param direction Threshold direction. Scalar hazards use above/below rules.
#' @param duration Minimum consecutive duration in input time steps.
#' @param aggregation Event-severity aggregation rule.
#' @param parameters Additional parameters. Multivariate hazards require
#'   `clauses`, each with `variable`, `direction`, and threshold or lower/upper.
#' @param vulnerability Optional vulnerability metadata.
#' @param reference Scientific/reference provenance for the rule. For generic
#'   disease/lodging proxies this should identify the user rule or source.
#' @param metadata Additional metadata.
#' @param hazard_id Stable identifier generated from name/type when omitted.
#' @param validate Run S7 validation.
#' @return An S7 `AcrHazard` object.
#' @export
#' @seealso [AcrHazard()], [climaterisk_extremes()], [climaterisk_compound()]
#'   Extended executable examples are installed in
#'   `inst/examples/climaterisk_hazard.R`.
#' @references
#'
#'   IPCC (2021). Climate Change 2021: The Physical Science Basis.
#'   Annex VI: Climatic impact-driver and extreme indices. Cambridge
#'   University Press.
#'
#'   Zscheischler, J. et al. (2018). Future climate risk from
#'   compound events. Nature Climate Change, 8, 469-477.
#' @examples
#'
#' heat <- climaterisk_hazard(
#'   "flowering heat", "heat", threshold = 36, duration = 2,
#'   vulnerability = list(flowering = 1), hazard_id = "heat_flowering")
#' heat@type
climaterisk_hazard <- function(
  name,
  type,
  variable = NULL,
  threshold = NULL,
  direction = NULL,
  duration = NULL,
  aggregation = NULL,
  parameters = list(),
  vulnerability = list(),
  reference = NA_character_,
  metadata = list(),
  hazard_id = NULL,
  validate = TRUE
) {
  if (!.acr_scalar_chr(name)) .acr_abort("{.arg name} must be one non-empty string.")
  type <- .acr_match_arg(type, c("heat","frost","dry_spell","water_deficit","water_excess","harvest_rain","disease_favorable","lodging_proxy","custom"), "type")
  def <- .acr_hazard_defaults(type)
  multi <- type %in% c("disease_favorable","lodging_proxy")
  if (multi) {
    if (is.null(parameters$clauses) || !is.list(parameters$clauses) || length(parameters$clauses) < 2L) {
      .acr_abort("Hazard type {.val {type}} requires parameters$clauses with at least two explicit weather clauses.")
    }
    invisible(lapply(seq_along(parameters$clauses), function(i) .acr_validate_clause(parameters$clauses[[i]], i)))
    variable <- "multivariable"; direction <- "at_or_above"; threshold <- 0
    if (is.null(duration)) duration <- def$duration
    if (is.null(aggregation)) aggregation <- def$aggregation
    if (is.na(reference) || !nzchar(reference)) .acr_warn("Multivariate hazard {.val {type}} has no scientific/reference provenance; the rule remains auditable but should not be generalized beyond its stated use.")
    if (type == "disease_favorable" && is.null(parameters$interpretation)) parameters$interpretation <- "weather_favorable_period_not_disease_incidence"
    if (type == "lodging_proxy" && is.null(parameters$interpretation)) parameters$interpretation <- "weather_proxy_not_mechanistic_lodging_probability"
  } else {
    variable <- if (is.null(variable)) def$variable else as.character(variable)
    direction <- if (is.null(direction)) def$direction else as.character(direction)
    threshold <- if (is.null(threshold)) def$threshold else threshold
    duration <- if (is.null(duration)) def$duration else duration
    aggregation <- if (is.null(aggregation)) def$aggregation else as.character(aggregation)
  }
  default_units <- c(tmin="degC",tmax="degC",tmean="degC",precip="mm",rh="%",rhmin="%",rhmax="%",leaf_wetness="h/day",wind="m/s",wind_gust="m/s",ks="1",depletion="mm",drainage="mm",surplus="mm")
  if (!multi && is.null(parameters$unit) && length(variable)==1L && variable %in% names(default_units)) parameters$unit <- unname(default_units[variable])
  if (multi) {
    for (i in seq_along(parameters$clauses)) {
      v <- parameters$clauses[[i]]$variable
      if (is.null(parameters$clauses[[i]]$unit) && v %in% names(default_units)) parameters$clauses[[i]]$unit <- unname(default_units[v])
    }
  }
  if (type=="water_excess" && is.null(parameters$interpretation)) parameters$interpretation <- "root_zone_surplus_or_deep_drainage_not_waterlogging"
  if (type=="frost" && is.null(parameters$interpretation)) parameters$interpretation <- "screen_air_temperature_threshold_not_canopy_temperature"
  if (type=="harvest_rain" && is.null(parameters$interpretation)) parameters$interpretation <- "weather_hazard_not_harvest_loss"
  if (is.null(hazard_id)) {
    id <- iconv(paste(type, name, sep="_"), to="ASCII//TRANSLIT")
    if (is.na(id)) id <- paste(type, name, sep="_")
    hazard_id <- gsub("(^_|_$)", "", gsub("[^a-z0-9]+", "_", tolower(id)))
  }
  obj <- AcrHazard(
    hazard_id=as.character(hazard_id), name=name, type=type,
    variable=as.character(variable), direction=as.character(direction), threshold=threshold,
    duration=as.integer(duration), aggregation=as.character(aggregation),
    parameters=parameters, vulnerability=vulnerability,
    reference=as.character(reference), metadata=metadata
  )
  if (isTRUE(validate)) S7::validate(obj)
  obj
}
