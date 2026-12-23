# S7 classes are used for small semantic specifications that benefit from
# strong contracts. Result/data objects remain S3 for ecosystem compatibility.

#' Formal crop/cultivar specification
#'
#' @format An S7 class object. Prefer [climaterisk_crop()] for construction.
#' @export
#' @seealso [climaterisk_crop()], [climaterisk_stage()], [climaterisk_plan()]
#' @references
#'
#'   Vaughan, D. et al. S7: an object oriented system
#'   successor to S3 and S4. R package. Specification objects only;
#'   result objects remain S3 for interoperability.
#'
#'   McMaster, G. S. and Wilhelm, W. W. (1997). Growing degree-days:
#'   one equation, two interpretations. Agricultural and Forest
#'   Meteorology, 87(4), 291-300.
#' @examples
#'
#' crop <- climaterisk_crop(
#'   "maize", "demo",
#'   stages = data.frame(
#'     stage_id = c("emergence", "vegetative", "flowering",
#'                  "grain_fill", "maturity"),
#'     thermal_end = c(50, 150, 200, 250, 300)),
#'   thermal = list(tbase = 10, tupper = 30),
#'   metadata = list(max_cycle_days = 120),
#'   source = "synthetic teaching profile")
#' S7::S7_inherits(crop, AcrCrop)
#' crop@stages
AcrCrop <- S7::new_class(
  "AcrCrop",
  properties = list(
    crop_id = S7::class_character,
    name = S7::class_character,
    cultivar = S7::class_character,
    stages = S7::class_data.frame,
    thermal = S7::class_list,
    photoperiod = S7::class_list,
    vernalization = S7::class_list,
    chill = S7::class_list,
    water = S7::class_list,
    vulnerability = S7::class_list,
    source = S7::class_character,
    metadata = S7::class_list
  ),
  validator = function(self) {
    problems <- character()
    if (!.acr_scalar_chr(self@crop_id)) problems <- c(problems, "@crop_id must be one non-empty string")
    if (!.acr_scalar_chr(self@name)) problems <- c(problems, "@name must be one non-empty string")
    if (!(length(self@cultivar) == 1L)) problems <- c(problems, "@cultivar must have length 1")
    st <- self@stages
    req <- c("stage_id", "label", "order", "thermal_start", "thermal_end")
    if (!all(req %in% names(st))) {
      problems <- c(problems, paste0("@stages must contain: ", paste(req, collapse = ", ")))
    } else if (nrow(st) < 1L) {
      problems <- c(problems, "@stages must contain at least one stage")
    } else {
      if (anyNA(st$stage_id) || any(!nzchar(st$stage_id))) problems <- c(problems, "@stages$stage_id must be non-missing and non-empty")
      if (anyDuplicated(st$stage_id)) problems <- c(problems, "@stages$stage_id must be unique")
      if (anyNA(st$order) || any(diff(st$order) <= 0)) problems <- c(problems, "@stages$order must be non-missing and strictly increasing")
      if (any(!is.finite(st$thermal_start)) || any(!is.finite(st$thermal_end))) problems <- c(problems, "stage thermal boundaries must be finite")
      if (any(st$thermal_start < 0 | st$thermal_end <= st$thermal_start, na.rm = TRUE)) {
        problems <- c(problems, "each stage must satisfy 0 <= thermal_start < thermal_end")
      }
      if (nrow(st) > 1L && any(abs(st$thermal_start[-1L] - st$thermal_end[-nrow(st)]) > sqrt(.Machine$double.eps), na.rm = TRUE)) {
        problems <- c(problems, "stage thermal intervals must be contiguous")
      }
    }
    th <- self@thermal
    if (!is.null(th$tbase) && (!is.numeric(th$tbase) || length(th$tbase) != 1L || !is.finite(th$tbase))) {
      problems <- c(problems, "@thermal$tbase must be one finite number")
    }
    if (!is.null(th$tupper) && (!is.numeric(th$tupper) || length(th$tupper) != 1L || is.na(th$tupper))) {
      problems <- c(problems, "@thermal$tupper must be one number")
    }
    if (!is.null(th$tbase) && !is.null(th$tupper) && is.finite(th$tupper) && th$tupper <= th$tbase) {
      problems <- c(problems, "@thermal$tupper must be greater than @thermal$tbase")
    }
    if (length(problems)) problems else NULL
  }
)



#' Formal agroclimatic hazard specification
#'
#' @format An S7 class object. Prefer [climaterisk_hazard()] for construction.
#' @export
#' @seealso [climaterisk_hazard()], [climaterisk_extremes()], [climaterisk_compound()]
#' @references
#'
#'   Vaughan, D. et al. S7: an object oriented system
#'   successor to S3 and S4. R package. Specification objects only;
#'   result objects remain S3 for interoperability.
#'
#'   IPCC (2021). Climate Change 2021: The Physical Science Basis.
#'   Annex VI: Climatic impact-driver and extreme indices. Cambridge
#'   University Press.
#' @examples
#'
#' heat <- climaterisk_hazard(
#'   "flowering heat", "heat", threshold = 36, duration = 2,
#'   vulnerability = list(flowering = 1), hazard_id = "heat_flowering")
#' S7::S7_inherits(heat, AcrHazard)
#' heat@threshold
AcrHazard <- S7::new_class(
  "AcrHazard",
  properties = list(
    hazard_id = S7::class_character,
    name = S7::class_character,
    type = S7::class_character,
    variable = S7::class_character,
    direction = S7::class_character,
    threshold = S7::class_any,
    duration = S7::class_integer,
    aggregation = S7::class_character,
    parameters = S7::class_list,
    vulnerability = S7::class_list,
    reference = S7::class_character,
    metadata = S7::class_list
  ),
  validator = function(self) {
    problems <- character()
    allowed <- c("heat", "frost", "dry_spell", "water_deficit", "water_excess", "harvest_rain", "disease_favorable", "lodging_proxy", "custom")
    if (!.acr_scalar_chr(self@hazard_id)) problems <- c(problems, "@hazard_id must be one non-empty string")
    if (!.acr_scalar_chr(self@name)) problems <- c(problems, "@name must be one non-empty string")
    if (length(self@type) != 1L || !self@type %in% allowed) problems <- c(problems, paste0("@type must be one of: ", paste(allowed, collapse=", ")))
    if (length(self@direction) != 1L || !self@direction %in% c("above", "below", "at_or_above", "at_or_below")) problems <- c(problems, "@direction is invalid")
    multi <- self@type %in% c("disease_favorable", "lodging_proxy")
    if (!multi && (!is.numeric(self@threshold) || length(self@threshold) != 1L || !is.finite(self@threshold))) problems <- c(problems, "@threshold must be one finite numeric value")
    if (multi) {
      clauses <- self@parameters$clauses
      if (!is.list(clauses) || length(clauses) < 2L) problems <- c(problems, "multivariate hazards require parameters$clauses with at least two clauses")
    }
    if (length(self@duration) != 1L || is.na(self@duration) || self@duration < 1L) problems <- c(problems, "@duration must be a positive integer")
    if (!.acr_scalar_chr(self@aggregation)) problems <- c(problems, "@aggregation must be one non-empty string")
    if (length(problems)) problems else NULL
  }
)

#' Formal analysis-plan specification
#'
#' @format An S7 class object. Prefer [climaterisk_plan()] for construction.
#' @export
#' @seealso [climaterisk_plan()], [climaterisk_workflow()], [climaterisk_doctor()]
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
#'                          sowing_dates = "02-01", seed = 1)
#' S7::S7_inherits(plan, AcrPlan)
AcrPlan <- S7::new_class(
  "AcrPlan",
  properties = list(
    weather = S7::class_any,
    crop = S7::class_any,
    hazards = S7::class_list,
    sowing_dates = S7::class_any,
    locations = S7::class_any,
    years_members = S7::class_any,
    scenario = S7::class_any,
    uncertainty = S7::class_any,
    backend = S7::class_character,
    seed = S7::class_any,
    strict = S7::class_logical,
    metadata = S7::class_list
  ),
  validator = function(self) {
    problems <- character()
    if (!inherits(self@weather, "acr_weather")) problems <- c(problems, "@weather must inherit from 'acr_weather'")
    if (!is.null(self@crop) && !.acr_is_crop(self@crop)) problems <- c(problems, "@crop must be NULL or an AcrCrop")
    if (length(self@hazards) && any(!vapply(self@hazards, .acr_is_hazard, logical(1)))) problems <- c(problems, "@hazards must contain only AcrHazard objects")
    if (!is.null(self@scenario) && !.acr_is_scenario_spec(self@scenario)) problems <- c(problems, "@scenario must be NULL or an AcrScenarioSpec")
    if (length(self@backend) != 1L || !nzchar(self@backend)) problems <- c(problems, "@backend must be one non-empty string")
    if (length(self@strict) != 1L || is.na(self@strict)) problems <- c(problems, "@strict must be one non-missing logical")
    if (!is.null(self@seed) && (!is.numeric(self@seed) || length(self@seed) != 1L || !is.finite(self@seed))) {
      problems <- c(problems, "@seed must be NULL or one finite number")
    }
    if (length(problems)) problems else NULL
  }
)

#' Formal climate-scenario specification
#'
#' Stores the scientific contract used to compare a reference climate with
#' future climate-model members. Prefer creation through
#' [climaterisk_scenario()], which validates periods, calendars, member
#' metadata, and bias-adjustment settings before constructing this object.
#'
#' @format An S7 class object.
#' @export
#' @seealso [climaterisk_scenario()], [climaterisk_uncertainty()]
#' @references
#'
#'   Vaughan, D. et al. S7: an object oriented system
#'   successor to S3 and S4. R package. Specification objects only;
#'   result objects remain S3 for interoperability.
#'
#'   Hawkins, E. and Sutton, R. (2009). The potential to narrow
#'   uncertainty in regional climate predictions. Bulletin of the
#'   American Meteorological Society, 90(8), 1095-1107.
#' @examples
#'
#' # Constructed and validated by climaterisk_scenario(); see its
#' # example and inst/examples/climaterisk_scenario.R. The class
#' # itself is the stored contract:
#' AcrScenarioSpec
AcrScenarioSpec <- S7::new_class(
  "AcrScenarioSpec",
  properties = list(
    scenario_id = S7::class_character,
    baseline_period = S7::class_character,
    future_period = S7::class_character,
    gcm = S7::class_character,
    member = S7::class_character,
    ssp = S7::class_character,
    calendar = S7::class_character,
    bias_adjustment = S7::class_character,
    training_period = S7::class_character,
    spatial_resolution = S7::class_any,
    provenance = S7::class_list
  ),
  validator = function(self) {
    problems <- character()
    if (!.acr_scalar_chr(self@scenario_id)) problems <- c(problems, "@scenario_id must be one non-empty string")
    period_ok <- function(x) length(x) == 2L && is.character(x) && all(!is.na(x)) && all(nzchar(x))
    if (!period_ok(self@baseline_period)) problems <- c(problems, "@baseline_period must contain two ISO date strings")
    if (!period_ok(self@future_period)) problems <- c(problems, "@future_period must contain two ISO date strings")
    if (length(self@training_period) && !period_ok(self@training_period)) problems <- c(problems, "@training_period must be empty or contain two ISO date strings")
    if (length(self@calendar) != 1L || !self@calendar %in% c("gregorian", "noleap", "365_day", "360_day")) problems <- c(problems, "@calendar is unsupported")
    if (length(self@bias_adjustment) != 1L || !self@bias_adjustment %in% c("none", "qmap", "xsdba")) problems <- c(problems, "@bias_adjustment must be none, qmap, or xsdba")
    if (!length(self@gcm) || !length(self@member) || !length(self@ssp)) problems <- c(problems, "@gcm, @member, and @ssp must contain scenario-member metadata")
    if (length(self@gcm) != length(self@member) || length(self@gcm) != length(self@ssp)) problems <- c(problems, "@gcm, @member, and @ssp must have equal lengths")
    if (length(problems)) problems else NULL
  }
)
