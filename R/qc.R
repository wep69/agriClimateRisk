.acr_qc_add <- function(flags, rows, variable, check, message, severity = "warning") {
  if (!length(rows)) return(flags)
  add <- tibble::tibble(
    row = as.integer(rows),
    site_id = NA_character_,
    date = as.Date(NA),
    variable = as.character(variable),
    check = as.character(check),
    severity = as.character(severity),
    message = as.character(message)
  )
  rbind(flags, add)
}

.acr_default_limits <- function() list(
  tmin = c(-60, 60), tmax = c(-60, 65), tmean = c(-60, 65),
  precip = c(0, 1000), rh = c(0, 100), rhmin = c(0,100), rhmax = c(0,100), ea = c(0,15), wind = c(0, 100), wind_gust = c(0, 150), leaf_wetness = c(0,24)
)

.acr_linear_fill <- function(v, max_gap = Inf) {
  if (!anyNA(v)) return(list(value = v, repaired = integer()))
  ok <- which(!is.na(v)); bad <- which(is.na(v))
  if (length(ok) < 2L) return(list(value = v, repaired = integer()))
  runs <- split(bad, cumsum(c(1L, diff(bad) != 1L)))
  eligible <- unlist(runs[vapply(runs, length, integer(1)) <= max_gap], use.names = FALSE)
  eligible <- eligible[eligible > min(ok) & eligible < max(ok)]
  out <- v
  if (length(eligible)) out[eligible] <- approx(ok, v[ok], xout = eligible)$y
  list(value = out, repaired = eligible)
}

.acr_climatology_fill <- function(v, dates) {
  doy <- .acr_doy(dates)
  means <- tapply(v, doy, mean, na.rm = TRUE)
  bad <- which(is.na(v))
  out <- v
  vals <- means[as.character(doy[bad])]
  eligible <- bad[is.finite(vals)]
  out[eligible] <- as.numeric(means[as.character(doy[eligible])])
  list(value = out, repaired = eligible)
}

#' Quality-control standardized weather data
#'
#' QC is non-destructive by default. Repair only occurs when `action = "repair"`
#' and an explicit imputation strategy is supplied.
#'
#' @param x An `acr_weather` object.
#' @param checks QC checks to perform.
#' @param limits Optional named physical-limit list.
#' @param max_gap Maximum gap length eligible for repair.
#' @param action `flag`, `error`, or `repair`.
#' @param impute Missing-value repair method.
#' @param backend Currently `native` only.
#' @param strict Whether invalid repair requests stop.
#' @param ... Reserved.
#' @return An `acr_qc` object.
#' @usage
#' climaterisk_qc(
#'   x,
#'   checks = c(
#'     "duplicates", "bounds", "consistency", "missing",
#'     "flatline", "jumps", "units", "resolution"
#'   ),
#'   limits = NULL,
#'   max_gap = NULL,
#'   action = c("flag", "error", "repair"),
#'   impute = c("none", "linear", "climatology", "backend"),
#'   backend = "native",
#'   strict = TRUE,
#'   ...
#' )
#' @export
#' @seealso [climaterisk_weather()], [climaterisk_doctor()]
#'   Extended executable examples are installed in
#'   `inst/examples/climaterisk_qc.R`.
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
#' q <- climaterisk_qc(w)
#' summary(q)
climaterisk_qc <- function(
  x,
  checks = c("duplicates", "bounds", "consistency", "missing", "flatline", "jumps", "units", "resolution"),
  limits = NULL,
  max_gap = NULL,
  action = c("flag", "error", "repair"),
  impute = c("none", "linear", "climatology", "backend"),
  backend = "native",
  strict = TRUE,
  ...
) {
  if (!inherits(x, "acr_weather")) .acr_abort("{.arg x} must inherit from 'acr_weather'.")
  if (!is.logical(strict) || length(strict) != 1L || is.na(strict)) .acr_abort("{.arg strict} must be one non-missing logical value.")
  action <- .acr_match_arg(action, c("flag", "error", "repair"), "action")
  impute <- .acr_match_arg(impute, c("none", "linear", "climatology", "backend"), "impute")
  allowed <- c("duplicates", "bounds", "consistency", "missing", "flatline", "jumps", "units", "resolution")
  if (any(!checks %in% allowed)) .acr_abort("Unknown QC checks: {paste(setdiff(checks, allowed), collapse = ', ')}.")
  if (backend != "native") .acr_abort("The current version implements only backend = 'native' for QC.")
  if (action == "repair" && impute == "none") .acr_abort("Repair requires an explicit imputation method.")
  if (impute == "backend") .acr_abort("Backend imputation is reserved for a later release.")
  if (is.null(max_gap)) max_gap <- Inf
  if (!is.numeric(max_gap) || length(max_gap) != 1L || max_gap < 0) .acr_abort("{.arg max_gap} must be non-negative.")

  d <- x$data
  flags <- tibble::tibble(row = integer(), site_id = character(), date = as.Date(character()), variable = character(), check = character(), severity = character(), message = character())
  add_rows <- function(rows, variable, check, message, severity = "warning") {
    if (!length(rows)) return(invisible(NULL))
    flags <<- rbind(flags, tibble::tibble(
      row = as.integer(rows), site_id = as.character(d$.site_id[rows]), date = d$.date[rows],
      variable = variable, check = check, severity = severity, message = message
    ))
  }

  if ("duplicates" %in% checks) {
    dup <- which(duplicated(paste(d$.site_id, d$.date)))
    add_rows(dup, ".date", "duplicates", "Duplicated site/date record.", "error")
  }
  if ("bounds" %in% checks) {
    lim <- .acr_default_limits(); if (!is.null(limits)) lim[names(limits)] <- limits
    for (v in intersect(names(lim), names(d))) {
      z <- d[[v]]; rng <- lim[[v]]
      bad <- which(!is.na(z) & (z < rng[1] | z > rng[2]))
      add_rows(bad, v, "bounds", paste0("Value outside [", rng[1], ", ", rng[2], "]."))
    }
  }
  if ("consistency" %in% checks && all(c("tmin", "tmax") %in% names(d))) {
    bad <- which(!is.na(d$tmin) & !is.na(d$tmax) & d$tmin > d$tmax)
    add_rows(bad, "tmin/tmax", "consistency", "Tmin exceeds Tmax.", "error")
  }
  if ("consistency" %in% checks && all(c("rhmin", "rhmax") %in% names(d))) {
    bad <- which(!is.na(d$rhmin) & !is.na(d$rhmax) & d$rhmin > d$rhmax)
    add_rows(bad, "rhmin/rhmax", "consistency", "RHmin exceeds RHmax.", "error")
  }
  if ("missing" %in% checks) {
    for (v in x$schema$canonical) add_rows(which(is.na(d[[v]])), v, "missing", "Missing weather observation.")
  }
  if ("flatline" %in% checks) {
    for (v in intersect(c("tmin", "tmax", "tmean"), names(d))) {
      for (site in unique(d$.site_id)) {
        ii <- which(d$.site_id == site); z <- d[[v]][ii]
        if (length(z) >= 7L) {
          for (j in seq_len(length(z) - 6L)) {
            w <- z[j:(j + 6L)]
            if (all(!is.na(w)) && length(unique(w)) == 1L) add_rows(ii[j:(j + 6L)], v, "flatline", "At least seven consecutive identical values.")
          }
        }
      }
    }
  }
  if ("jumps" %in% checks) {
    for (v in intersect(c("tmin", "tmax", "tmean"), names(d))) {
      for (site in unique(d$.site_id)) {
        ii <- which(d$.site_id == site); z <- d[[v]][ii]
        jj <- which(c(FALSE, abs(diff(z)) > 20))
        add_rows(ii[jj], v, "jumps", "Day-to-day temperature jump exceeds 20 degC.")
      }
    }
  }
  if ("units" %in% checks) {
    miss <- x$schema$canonical[is.na(x$schema$standard_unit) | !nzchar(x$schema$standard_unit)]
    if (length(miss)) .acr_warn("Missing standardized units for: {paste(miss, collapse = ', ')}.")
  }
  if ("resolution" %in% checks) {
    for (site in unique(d$.site_id)) {
      dd <- sort(unique(d$.date[d$.site_id == site]))
      if (length(dd) > 1L) {
        gaps <- .acr_date_gaps(dd, x$time$calendar)
        if (any(gaps != 1L)) {
          rows <- which(d$.site_id == site)[1L]
          add_rows(rows, ".date", "resolution", "Daily series has one or more date gaps.")
        }
      }
    }
  }

  flags <- unique(flags)
  summary_tbl <- if (nrow(flags)) {
    z <- aggregate(row ~ check + severity, data = flags, FUN = length)
    names(z)[names(z) == "row"] <- "n_flags"; tibble::as_tibble(z)
  } else tibble::tibble(check = character(), severity = character(), n_flags = integer())

  repaired <- NULL; repairs <- tibble::tibble(row = integer(), site_id = character(), date = as.Date(character()), variable = character(), method = character())
  if (action == "repair") {
    rd <- d
    vars <- x$schema$canonical
    for (site in unique(rd$.site_id)) {
      ii <- which(rd$.site_id == site)
      for (v in vars) {
        res <- if (impute == "linear") .acr_linear_fill(rd[[v]][ii], max_gap) else .acr_climatology_fill(rd[[v]][ii], rd$.date[ii])
        if (length(res$repaired)) {
          global <- ii[res$repaired]
          rd[[v]][global] <- res$value[res$repaired]
          repairs <- rbind(repairs, tibble::tibble(row = global, site_id = site, date = rd$.date[global], variable = v, method = impute))
        }
      }
    }
    repaired <- x
    repaired$data <- rd
    repaired$provenance$repair <- list(method = impute, n = nrow(repairs), timestamp_utc = .acr_now())
    repaired$hash <- .acr_hash(list(parent = x$hash, repaired = rd))
  }

  if (action == "error" && nrow(flags)) .acr_abort("QC detected {nrow(flags)} flagged observations/records. Inspect with action = 'flag'.")
  .acr_new_s3("acr_qc", data = d, flags = flags, summary = summary_tbl, repairs = repairs, repaired = repaired,
              settings = list(checks = checks, limits = limits, max_gap = max_gap, action = action, impute = impute, backend = backend, strict = strict),
              provenance = .acr_provenance("climaterisk_qc", x$hash))
}

#' @exportS3Method
print.acr_qc <- function(x, ...) {
  .acr_compact_print(x, "acr_qc", c(paste0("flags: ", nrow(x$flags)), paste0("repairs: ", nrow(x$repairs)), paste0("action: ", x$settings$action)))
}
#' @exportS3Method
summary.acr_qc <- function(object, ...) object$summary
