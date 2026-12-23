.acr_var_aliases <- c(
  tmin = "tmin", tmax = "tmax", tmean = "tmean", precip = "precip",
  rh = "rh", rhmin = "rhmin", rhmax = "rhmax", ea = "ea", wind = "wind", wind_gust = "wind_gust", radiation = "radiation", leaf_wetness = "leaf_wetness"
)

.acr_infer_variables <- function(data) {
  out <- character()
  for (nm in names(.acr_var_aliases)) if (nm %in% names(data)) out[nm] <- nm
  out
}

.acr_standard_unit <- function(var) {
  switch(var,
    tmin = "degC", tmax = "degC", tmean = "degC",
    precip = "mm", rh = "%", rhmin = "%", rhmax = "%", ea = "kPa", wind = "m/s", wind_gust = "m/s", radiation = "MJ/m2/day", leaf_wetness = "h/day",
    NA_character_
  )
}

.acr_convert_unit <- function(x, from, var) {
  if (!is.numeric(x)) .acr_abort("Mapped weather variable {.val {var}} must be numeric.")
  from <- trimws(from)
  target <- .acr_standard_unit(var)
  if (var %in% c("tmin", "tmax", "tmean")) {
    if (from %in% c("degC", "C", "celsius", "Celsius", "\u00b0C")) return(x)
    if (from %in% c("K", "kelvin", "Kelvin")) return(x - 273.15)
    if (from %in% c("degF", "F", "fahrenheit", "Fahrenheit", "\u00b0F")) return((x - 32) * 5/9)
  }
  if (var == "precip") {
    if (from %in% c("mm", "kg/m2", "kg m-2")) return(x)
    if (from == "cm") return(x * 10)
    if (from == "m") return(x * 1000)
  }
  if (var %in% c("rh", "rhmin", "rhmax") && from %in% c("%", "percent", "pct")) return(x)
  if (var == "ea") {
    if (from %in% c("kPa", "kpa")) return(x)
    if (from %in% c("hPa", "hpa", "mbar")) return(x/10)
    if (from %in% c("Pa", "pa")) return(x/1000)
  }
  if (var %in% c("wind", "wind_gust")) {
    if (from %in% c("m/s", "m s-1")) return(x)
    if (from %in% c("km/h", "km h-1")) return(x / 3.6)
  }
  if (var == "radiation" && from %in% c("MJ/m2/day", "MJ m-2 day-1")) return(x)
  if (var == "leaf_wetness" && from %in% c("h/day", "hour/day", "hours/day", "h d-1")) return(x)
  .acr_abort("Unsupported unit {.val {from}} for {.val {var}}. Expected a unit convertible to {.val {target}}.")
}

#' Standardize weather data for agroclimatic analysis
#'
#' Creates an auditable weather object without imputing or silently repairing
#' observations. Temperature is standardized to degrees Celsius and
#' precipitation to millimetres when conversion is explicitly supported.
#'
#' @param data A data frame or tibble. The current version focuses on tabular inputs.
#' @param date Name of the date column.
#' @param station Optional station/site column name or scalar station ID.
#' @param lon,lat Optional longitude/latitude column names or scalar values.
#' @param variables Named character mapping from canonical variables to source columns.
#' @param units Named character vector of source units, keyed by canonical variable.
#' @param calendar Calendar identifier.
#' @param tz Time zone metadata.
#' @param source Source/provenance label.
#' @param metadata Additional metadata list.
#' @param strict Stop on scientific/schema problems when `TRUE`.
#' @return An S3 object of class `acr_weather`.
#' @usage
#' climaterisk_weather(
#'   data,
#'   date = "date",
#'   station = NULL,
#'   lon = NULL,
#'   lat = NULL,
#'   variables = NULL,
#'   units = NULL,
#'   calendar = c("gregorian", "noleap", "365_day", "360_day"),
#'   tz = "UTC",
#'   source = "user",
#'   metadata = list(),
#'   strict = TRUE
#' )
#' @export
#' @seealso [climaterisk_qc()], [climaterisk_indices()], [climaterisk_plan()]
#'   Extended executable examples are installed in
#'   `inst/examples/climaterisk_weather.R`.
#' @references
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
#' w
climaterisk_weather <- function(
  data,
  date = "date",
  station = NULL,
  lon = NULL,
  lat = NULL,
  variables = NULL,
  units = NULL,
  calendar = c("gregorian", "noleap", "365_day", "360_day"),
  tz = "UTC",
  source = "user",
  metadata = list(),
  strict = TRUE
) {
  calendar <- .acr_match_arg(calendar, c("gregorian", "noleap", "365_day", "360_day"), "calendar")
  if (!is.logical(strict) || length(strict) != 1L || is.na(strict)) .acr_abort("{.arg strict} must be one non-missing logical value.")
  if (!is.data.frame(data)) {
    .acr_abort("The current version accepts tabular weather inputs (`data.frame`/`tibble`). Spatial raster ingestion is introduced later.")
  }
  raw <- data
  if (!is.character(date) || length(date) != 1L || !date %in% names(data)) .acr_abort("{.arg date} must name an existing column.")
  d <- .acr_as_date(data[[date]], "date")
  if (anyNA(d)) .acr_abort("Weather dates cannot be missing in the current version.")
  if (calendar == "360_day") {
    .acr_abort("The 360_day calendar requires a calendar-aware time backend and remains unsupported by the tabular 0.6.0 engine; no silent Gregorian conversion is performed.")
  }
  if (calendar %in% c("noleap", "365_day") && any(format(d, "%m-%d") == "02-29")) {
    .acr_abort("Calendar {.val {calendar}} cannot contain February 29.")
  }

  if (is.null(variables)) variables <- .acr_infer_variables(data)
  if (!is.character(variables) || is.null(names(variables)) || any(!nzchar(names(variables)))) {
    .acr_abort("{.arg variables} must be a named character vector such as c(tmin='TMIN', tmax='TMAX', precip='RAIN').")
  }
  names(variables) <- vctrs::vec_as_names(names(variables), repair = "check_unique")
  unknown <- setdiff(names(variables), names(.acr_var_aliases))
  if (length(unknown)) .acr_abort("Unknown canonical weather variables: {paste(unknown, collapse = ', ')}.")
  missing_cols <- setdiff(unname(variables), names(data))
  if (length(missing_cols)) .acr_abort("Mapped source columns not found: {paste(missing_cols, collapse = ', ')}.")
  if (!length(variables)) .acr_abort("No recognized weather variables were mapped.")

  if (is.null(units)) units <- character()
  if (is.null(names(units))) names(units) <- character(length(units))
  missing_units <- setdiff(names(variables), names(units))
  if (length(missing_units)) {
    .acr_abort("Explicit units are required for mapped variables in the current version. Missing: {paste(missing_units, collapse = ', ')}.")
  }

  out <- tibble::tibble(.date = d)
  if (!is.null(station)) {
    if (length(station) == 1L && is.character(station) && station %in% names(data)) {
      out$.station <- as.character(data[[station]])
    } else if (length(station) == 1L) {
      out$.station <- rep(as.character(station), nrow(data))
    } else if (length(station) == nrow(data)) {
      out$.station <- as.character(station)
    } else {
      .acr_abort("{.arg station} must be a scalar, an existing column name, or a vector with one value per row.")
    }
  }
  get_coord <- function(z, nm) {
    if (is.null(z)) return(NULL)
    if (length(z) == 1L && is.character(z) && z %in% names(data)) return(as.numeric(data[[z]]))
    if (length(z) == 1L && is.numeric(z)) return(rep(as.numeric(z), nrow(data)))
    if (is.numeric(z) && length(z) == nrow(data)) return(as.numeric(z))
    .acr_abort("{.arg {nm}} must be a numeric scalar/vector or an existing column name.")
  }
  xv <- get_coord(lon, "lon"); yv <- get_coord(lat, "lat")
  if (!is.null(xv)) out$.lon <- xv
  if (!is.null(yv)) out$.lat <- yv
  if (!is.null(xv) && (any(!is.finite(xv)) || any(xv < -180 | xv > 180, na.rm = TRUE))) .acr_abort("Longitude must be finite and lie in [-180, 180].")
  if (!is.null(yv) && (any(!is.finite(yv)) || any(yv < -90 | yv > 90, na.rm = TRUE))) .acr_abort("Latitude must be finite and lie in [-90, 90].")

  std_units <- character()
  for (var in names(variables)) {
    src <- variables[[var]]
    out[[var]] <- .acr_convert_unit(data[[src]], units[[var]], var)
    std_units[var] <- .acr_standard_unit(var)
  }
  if ("precip" %in% names(out) && any(out$precip < 0, na.rm = TRUE)) .acr_abort("Precipitation cannot be negative.")
  for (rv in intersect(c("rh","rhmin","rhmax"),names(out))) if (any(out[[rv]]<0 | out[[rv]]>100,na.rm=TRUE)) .acr_abort("Relative humidity variables must lie in [0, 100] percent.")
  if ("ea" %in% names(out) && any(out$ea < 0,na.rm=TRUE)) .acr_abort("Actual vapour pressure cannot be negative.")
  if ("wind" %in% names(out) && any(out$wind < 0,na.rm=TRUE)) .acr_abort("Wind speed cannot be negative.")
  if ("wind_gust" %in% names(out) && any(out$wind_gust < 0,na.rm=TRUE)) .acr_abort("Wind-gust speed cannot be negative.")
  if ("leaf_wetness" %in% names(out) && any(out$leaf_wetness < 0 | out$leaf_wetness > 24,na.rm=TRUE)) .acr_abort("Daily leaf-wetness duration must lie in [0, 24] hours.")
  if ("radiation" %in% names(out) && any(out$radiation < 0,na.rm=TRUE)) .acr_abort("Radiation cannot be negative.")
  if (all(c("tmin", "tmax") %in% names(out)) && any(out$tmin > out$tmax, na.rm = TRUE)) {
    msg <- "Some rows have Tmin > Tmax. Use climaterisk_qc() to inspect them."
    if (isTRUE(strict)) .acr_abort(msg) else .acr_warn(msg)
  }

  if (".station" %in% names(out)) {
    if (anyNA(out$.station) || any(!nzchar(out$.station))) .acr_abort("Station/site identifiers cannot be missing or empty.")
    out$.site_id <- out$.station
  } else if (all(c(".lon", ".lat") %in% names(out))) {
    out$.site_id <- paste(format(out$.lon, trim = TRUE), format(out$.lat, trim = TRUE), sep = ",")
  } else {
    out$.site_id <- "site_1"
  }
  ord <- order(out$.site_id, out$.date)
  out <- out[ord, , drop = FALSE]

  schema <- tibble::tibble(
    canonical = names(variables),
    source_column = unname(variables),
    source_unit = unname(units[names(variables)]),
    standard_unit = unname(std_units[names(variables)])
  )
  time <- list(calendar = calendar, tz = tz, start = min(out$.date), end = max(out$.date), n_dates = length(unique(out$.date)))
  space <- list(site_ids = unique(out$.site_id), n_sites = length(unique(out$.site_id)), has_coordinates = all(c(".lon", ".lat") %in% names(out)))
  input_hash <- .acr_hash(list(data = raw, variables = variables, units = units, calendar = calendar, tz = tz))
  prov <- .acr_provenance("climaterisk_weather", input_hash, list(source = source, metadata = metadata))

  .acr_new_s3("acr_weather", data = out, raw = raw, schema = schema, units = std_units, time = time, space = space, provenance = prov, hash = input_hash)
}

#' @exportS3Method
print.acr_weather <- function(x, ...) {
  .acr_compact_print(x, "acr_weather", c(
    paste0("rows: ", nrow(x$data), " | sites: ", x$space$n_sites),
    paste0("period: ", x$time$start, " to ", x$time$end, " | calendar: ", x$time$calendar),
    paste0("variables: ", paste(x$schema$canonical, collapse = ", "))
  ))
}
