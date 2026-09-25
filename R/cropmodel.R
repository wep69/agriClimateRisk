# Crop-model output adapters for agriClimateRisk 0.7.0.
#
# These adapters IMPORT already-generated model output. They do not execute,
# calibrate, parameterize, or reproduce the crop models themselves.

.acr_cropmodel_models <- c("canonical", "rwofost", "apsim", "dssat", "pcse", "aquacrop")

.acr_cropmodel_defaults <- function(model) {
  model <- .acr_match_arg(model, .acr_cropmodel_models, "model")
  out <- list(
    date = c(".date", "date", "Date"),
    site = c(".site_id", "site_id", "site", "station", "Station"),
    case = c("case_id", "sowing_id", "SimulationName", "SimulationID"),
    sowing_date = c("sowing_date", "SowingDate"),
    stage = c("stage_id", "stage", "STAGE", "Stage", "StageName"),
    development = c("development_index", "DVS"),
    lai = c("lai", "LAI", "LAID"),
    canopy_cover = c("canopy_cover", "CanopyCover", "CC"),
    biomass = c("biomass", "TAGP", "CWAD", "Biomass"),
    soil_moisture = c("soil_moisture", "SM", "SWXD"),
    root_depth = c("root_depth", "RD"),
    transpiration = c("transpiration", "TRA"),
    water_stress = c("water_stress", "tr_ratio")
  )
  if (model == "rwofost") {
    out$date <- c("date", "Date"); out$development <- c("DVS")
    out$stage <- character(); out$biomass <- c("TAGP", "WAGT", "biomass")
  } else if (model == "pcse") {
    out$date <- c("day", "date", "Date"); out$development <- c("DVS")
    out$stage <- c("STAGE", "stage"); out$biomass <- c("TAGP", "biomass")
  } else if (model == "apsim") {
    out$date <- c("Clock.Today", "Date", "Today", "date")
    out$stage <- c("Phenology.StageName", "StageName", "Phenology.CurrentStageName", "stage")
    out$development <- c("Phenology.Stage", "Stage", "stage_number")
    out$lai <- c("LAI", "Leaf.LAI", "lai")
    out$biomass <- c("AboveGround.Wt", "Biomass", "biomass")
  } else if (model == "dssat") {
    out$date <- c("DATE", "Date", "date")
    out$stage <- c("STAGE", "StageName")
    out$development <- c("GSTD", "GST", "DVS")
    out$lai <- c("LAID", "LAI")
    out$biomass <- c("CWAD", "TWAD", "biomass")
    out$soil_moisture <- c("SWXD", "SW", "soil_moisture")
    out$year <- c("YEAR", "YR")
    out$doy <- c("DOY")
  } else if (model == "aquacrop") {
    out$date <- c("date", "Date", "time")
    out$stage <- character()
    out$development <- c("growth_stage", "GrowthStage", "Stage")
    out$lai <- c("LAI", "lai")
    out$canopy_cover <- c("canopy_cover", "CanopyCover", "CC")
    out$year <- c("Year", "YEAR", "year")
    out$month <- c("Month", "MONTH", "month")
    out$day <- c("Day", "DAY", "day")
    out$dap <- c("dap", "DAP")
    out$biomass <- c("biomass", "Biomass")
    out$root_depth <- c("root_depth", "z_root", "RootDepth")
    out$water_stress <- c("tr_ratio", "TrRatio", "water_stress")
  }
  out
}

.acr_cropmodel_pick <- function(data, mapping, key, candidates, required = FALSE) {
  explicit <- mapping[[key]]
  if (!is.null(explicit)) {
    if (!is.character(explicit) || length(explicit) != 1L || !nzchar(explicit)) .acr_abort("external$mapping${key} must name one column.")
    if (!explicit %in% names(data)) .acr_abort("Mapped crop-model column {.val {explicit}} for {.field {key}} was not found.")
    return(explicit)
  }
  hit <- candidates[candidates %in% names(data)]
  if (length(hit)) return(hit[[1L]])
  if (isTRUE(required)) .acr_abort("Could not identify a crop-model column for {.field {key}}; provide external$mapping${key} explicitly.")
  NULL
}

.acr_cropmodel_as_df <- function(x, model) {
  if (inherits(x, "python.builtin.object")) {
    if (!requireNamespace("reticulate", quietly = TRUE)) .acr_abort("A Python crop-model object requires the optional reticulate package.")
    x <- reticulate::py_to_r(x)
  }
  if (is.data.frame(x)) return(as.data.frame(x, check.names = FALSE))
  if (model == "aquacrop" && is.list(x) && !is.null(x$crop_growth)) x <- x$crop_growth
  if (model == "pcse" && is.list(x) && length(x) && all(vapply(x, is.list, logical(1)))) {
    rows <- lapply(x, function(z) as.data.frame(z, stringsAsFactors = FALSE, check.names = FALSE))
    return(as.data.frame(do.call(rbind, rows), check.names = FALSE))
  }
  if (is.data.frame(x)) return(as.data.frame(x, check.names = FALSE))
  .acr_abort("Crop-model output must resolve to a data frame (or a supported PCSE/AquaCrop object).")
}

.acr_cropmodel_read <- function(spec) {
  model <- spec$model
  if (!is.null(spec$data)) return(.acr_cropmodel_as_df(spec$data, model))
  path <- spec$path
  if (is.null(path) || !.acr_scalar_chr(path) || !file.exists(path)) .acr_abort("external must contain data or an existing path.")
  ext <- tolower(tools::file_ext(path))
  if (model == "apsim" && ext %in% c("db", "out")) {
    if (!requireNamespace("apsimx", quietly = TRUE)) .acr_abort("Reading APSIM .db/.out files requires optional package 'apsimx'. Supply a data frame/CSV to use the native table adapter without apsimx.")
    if (ext == "db") return(.acr_cropmodel_as_df(apsimx::read_apsimx(file = basename(path), src.dir = dirname(path), value = if (is.null(spec$report)) "report" else spec$report, simplify = TRUE), model))
    return(.acr_cropmodel_as_df(apsimx::read_apsim(file = tools::file_path_sans_ext(basename(path)), src.dir = dirname(path), value = if (is.null(spec$report)) "report" else spec$report, silent = TRUE), model))
  }
  if (model == "dssat" && ext != "csv") {
    if (!requireNamespace("DSSAT", quietly = TRUE)) .acr_abort("Reading native DSSAT output files requires optional package 'DSSAT'. Supply a data frame/CSV to use the native table adapter without DSSAT.")
    return(.acr_cropmodel_as_df(DSSAT::read_output(path), model))
  }
  if (ext %in% c("csv", "txt")) return(utils::read.csv(path, check.names = FALSE, stringsAsFactors = FALSE))
  .acr_abort("Unsupported external crop-model file type {.val {ext}} for model {.val {model}}.")
}

.acr_cropmodel_spec <- function(external) {
  if (is.data.frame(external) || inherits(external, "python.builtin.object")) external <- list(model = "canonical", data = external)
  if (!is.list(external)) .acr_abort("{.arg external} must be a data frame/Python object or a list with model plus data/path.")
  model <- if (is.null(external$model)) "canonical" else tolower(as.character(external$model)[1L])
  model <- .acr_match_arg(model, .acr_cropmodel_models, "external$model")
  mapping <- external$mapping
  if (is.null(mapping)) mapping <- list()
  if (!is.list(mapping)) .acr_abort("external$mapping must be a named list.")
  list(model=model, data=external$data, path=external$path, mapping=mapping,
       stage_map=external$stage_map, source=if (is.null(external$source)) paste(model, "external output") else as.character(external$source)[1L],
       report=external$report, completion_stage=external$completion_stage,
       strict=if (is.null(external$strict)) TRUE else isTRUE(external$strict),
       units=if (is.null(external$units)) list() else external$units,
       metadata=if (is.null(external$metadata)) list() else external$metadata)
}

.acr_cropmodel_parse_date <- function(data, date_col, defaults, mapping, model, sowing_date = NULL) {
  if (!is.null(date_col)) return(.acr_as_date(data[[date_col]], paste0("external$", date_col)))
  if (model == "dssat") {
    ycol <- .acr_cropmodel_pick(data, mapping, "year", defaults$year, FALSE)
    dcol <- .acr_cropmodel_pick(data, mapping, "doy", defaults$doy, FALSE)
    if (!is.null(ycol) && !is.null(dcol)) {
      yy <- suppressWarnings(as.integer(data[[ycol]])); dd <- suppressWarnings(as.integer(data[[dcol]]))
      if (anyNA(yy) || anyNA(dd) || any(dd < 1L | dd > 366L)) .acr_abort("DSSAT YEAR/DOY fields could not be converted to calendar dates.")
      return(as.Date(sprintf("%04d-01-01", yy)) + dd - 1L)
    }
  }
  if (model == "aquacrop") {
    ycol <- .acr_cropmodel_pick(data, mapping, "year", defaults$year, FALSE)
    mcol <- .acr_cropmodel_pick(data, mapping, "month", defaults$month, FALSE)
    dcol <- .acr_cropmodel_pick(data, mapping, "day", defaults$day, FALSE)
    if (!is.null(ycol) && !is.null(mcol) && !is.null(dcol)) {
      return(.acr_as_date(sprintf("%04d-%02d-%02d", as.integer(data[[ycol]]), as.integer(data[[mcol]]), as.integer(data[[dcol]])), "AquaCrop day/month/year"))
    }
    dapcol <- .acr_cropmodel_pick(data, mapping, "dap", defaults$dap, FALSE)
    ss <- suppressWarnings(as.Date(sowing_date))
    if (!is.null(dapcol) && length(ss) == 1L && !is.na(ss)) {
      dap <- suppressWarnings(as.integer(data[[dapcol]]))
      if (anyNA(dap) || any(dap < 1L)) .acr_abort("AquaCrop DAP must be positive integers when used to reconstruct dates.")
      return(ss + dap - 1L)
    }
  }
  .acr_abort("Could not resolve crop-model output dates; provide external$mapping$date (or model-specific calendar fields).")
}

.acr_cropmodel_stage_map <- function(data, stage_col, dev_col, stage_map, crop, strict=TRUE) {
  expected <- crop@stages$stage_id
  if (!is.null(stage_col)) {
    ext <- as.character(data[[stage_col]])
    if (is.null(stage_map)) {
      norm <- function(z) gsub("[^a-z0-9]+", "_", tolower(trimws(z)))
      e_norm <- norm(ext); c_norm <- norm(expected)
      idx <- match(e_norm, c_norm)
      mapped <- expected[idx]
    } else if (is.atomic(stage_map) && !is.null(names(stage_map))) {
      mapped <- unname(as.character(stage_map[match(ext, names(stage_map))]))
    } else if (is.data.frame(stage_map) && all(c("external_stage","stage_id") %in% names(stage_map))) {
      mapped <- stage_map$stage_id[match(ext, as.character(stage_map$external_stage))]
    } else .acr_abort("Categorical stage_map must be a named vector or data frame with external_stage and stage_id.")
    if (any(!is.na(mapped) & !mapped %in% expected)) .acr_abort("stage_map maps to stage IDs not present in crop@stages.")
    if (!is.null(stage_map)) {
      targets <- if (is.atomic(stage_map)) as.character(unname(stage_map)) else as.character(stage_map$stage_id)
      if (!all(expected %in% targets)) .acr_abort("An explicit categorical stage_map must define every crop stage, even if a particular simulation does not reach all stages.")
    }
    if (isTRUE(strict) && anyNA(mapped)) .acr_abort("Some external stage labels are unmapped. Supply a complete external$stage_map or set strict=FALSE in the external specification.")
    return(list(stage_id=mapped, external_stage=ext, development=if (!is.null(dev_col)) suppressWarnings(as.numeric(data[[dev_col]])) else rep(NA_real_, nrow(data))))
  }
  if (is.null(dev_col)) .acr_abort("External crop-model phenology requires either a categorical stage column or a numeric development index.")
  dev <- suppressWarnings(as.numeric(data[[dev_col]]))
  if (anyNA(dev)) .acr_abort("Crop-model development index must be numeric and non-missing for rows used by the adapter.")
  if (!is.data.frame(stage_map) || !all(c("stage_id","development_min","development_max") %in% names(stage_map))) {
    .acr_abort("Numeric development indices require external$stage_map with stage_id, development_min, and development_max.")
  }
  if (any(!stage_map$stage_id %in% expected)) .acr_abort("Numeric stage_map contains stage IDs not present in crop@stages.")
  if (anyDuplicated(stage_map$stage_id)) .acr_abort("Numeric stage_map must define each crop stage once.")
  if (!all(expected %in% stage_map$stage_id)) .acr_abort("Numeric stage_map must define every crop stage so completion remains auditable.")
  mn <- as.numeric(stage_map$development_min); mx <- as.numeric(stage_map$development_max)
  if (anyNA(mn) || anyNA(mx) || any(mx <= mn)) .acr_abort("Each numeric stage-map interval must satisfy development_min < development_max.")
  ord <- order(mn); mn <- mn[ord]; mx <- mx[ord]; sm <- stage_map[ord,,drop=FALSE]
  if (length(mn) > 1L && any(mn[-1L] < mx[-length(mx)])) .acr_abort("Numeric stage-map intervals must not overlap.")
  mapped <- rep(NA_character_, length(dev))
  for (j in seq_len(nrow(sm))) {
    take <- dev >= mn[j] & if (j == nrow(sm)) dev <= mx[j] else dev < mx[j]
    mapped[take] <- as.character(sm$stage_id[j])
  }
  if (isTRUE(strict) && anyNA(mapped)) .acr_abort("Some development-index values fall outside external$stage_map intervals.")
  list(stage_id=mapped, external_stage=as.character(dev), development=dev)
}

.acr_cropmodel_import <- function(external, crop, sowing_date, weather, allow_incomplete=TRUE) {
  spec <- .acr_cropmodel_spec(external)
  strict <- spec$strict
  raw <- .acr_cropmodel_read(spec)
  if (!nrow(raw)) .acr_abort("External crop-model output has no rows.")
  defaults <- .acr_cropmodel_defaults(spec$model)
  mapping <- spec$mapping
  date_col <- .acr_cropmodel_pick(raw, mapping, "date", defaults$date, FALSE)
  dates <- .acr_cropmodel_parse_date(raw, date_col, defaults, mapping, spec$model, sowing_date=sowing_date)
  site_col <- .acr_cropmodel_pick(raw, mapping, "site", defaults$site, FALSE)
  case_col <- .acr_cropmodel_pick(raw, mapping, "case", defaults$case, FALSE)
  sow_col <- .acr_cropmodel_pick(raw, mapping, "sowing_date", defaults$sowing_date, FALSE)
  stage_col <- .acr_cropmodel_pick(raw, mapping, "stage", defaults$stage, FALSE)
  dev_col <- .acr_cropmodel_pick(raw, mapping, "development", defaults$development, FALSE)

  if (is.null(site_col)) {
    sites <- unique(weather$data$.site_id)
    if (length(sites) != 1L) .acr_abort("External output has no site field and weather contains multiple sites; map external$mapping$site.")
    site <- rep(sites, nrow(raw))
  } else site <- as.character(raw[[site_col]])
  if (anyNA(site) || any(!nzchar(site))) .acr_abort("External crop-model site identifiers cannot be missing/empty.")
  unknown <- setdiff(unique(site), unique(weather$data$.site_id))
  if (length(unknown)) .acr_abort("External crop-model site IDs are absent from weather: {paste(unknown, collapse=', ')}.")
  for (ss in unique(site)) {
    wr <- weather$data$.date[weather$data$.site_id == ss]
    er <- dates[site == ss]
    if (min(er) < min(wr) || max(er) > max(wr)) .acr_abort("External crop-model dates for site {.val {ss}} extend outside the weather anchor period.")
  }

  case <- if (is.null(case_col)) paste0(site, "_external") else as.character(raw[[case_col]])
  if (anyNA(case) || any(!nzchar(case))) .acr_abort("External crop-model case IDs cannot be missing/empty.")
  cases <- unique(case)

  if (!is.null(sow_col)) {
    sow <- .acr_as_date(raw[[sow_col]], paste0("external$", sow_col))
  } else {
    ss <- sowing_date
    if (is.character(ss) && length(ss) == 1L && grepl("^[0-1][0-9]-[0-3][0-9]$", ss)) {
      first_year <- tapply(dates, case, function(z) as.integer(format(min(z), "%Y")))
      bycase <- as.Date(paste0(first_year, "-", ss))
    } else {
      bycase <- .acr_as_date(ss, "sowing_date")
      if (length(bycase) == 1L) bycase <- rep(bycase, length(cases))
      if (length(bycase) != length(cases)) .acr_abort("Without an external sowing-date field, {.arg sowing_date} must have one date per external case.")
      names(bycase) <- cases
    }
    sow <- as.Date(bycase[match(case, names(bycase))], origin="1970-01-01")
  }
  if (anyNA(sow)) .acr_abort("Could not resolve sowing date for every external crop-model row.")

  mapped <- .acr_cropmodel_stage_map(raw, stage_col, dev_col, spec$stage_map, crop, strict)
  keep <- !is.na(mapped$stage_id)
  if (!all(keep)) {
    .acr_warn("Dropping {sum(!keep)} external crop-model rows with unmapped stages because external$strict is FALSE.")
    raw <- raw[keep,,drop=FALSE]; dates <- dates[keep]; site <- site[keep]; case <- case[keep]; sow <- sow[keep]
    mapped <- lapply(mapped, function(z) z[keep])
  }

  daily <- tibble::tibble(.site_id=site, sowing_id=case, sowing_date=sow, .date=dates,
                          external_stage=mapped$external_stage, stage_id=mapped$stage_id,
                          development_index=mapped$development)
  state_keys <- c("lai","canopy_cover","biomass","soil_moisture","root_depth","transpiration","water_stress")
  used <- list(date=date_col, site=site_col, case=case_col, sowing_date=sow_col, stage=stage_col, development=dev_col)
  for (key in state_keys) {
    col <- .acr_cropmodel_pick(raw, mapping, key, defaults[[key]], FALSE)
    used[[key]] <- col
    if (!is.null(col)) daily[[key]] <- suppressWarnings(as.numeric(raw[[col]]))
  }
  ord <- order(daily$.site_id, daily$sowing_id, daily$.date); daily <- daily[ord,,drop=FALSE]
  dup <- duplicated(paste(daily$.site_id, daily$sowing_id, daily$.date, sep="\r"))
  if (any(dup)) .acr_abort("External crop-model output must have at most one row per site/case/date after mapping.")

  st_order <- setNames(crop@stages$order, crop@stages$stage_id)
  bycase_key <- paste(daily$.site_id, daily$sowing_id, sep="\r")
  for (ii in split(seq_len(nrow(daily)), bycase_key)) {
    oo <- unname(st_order[daily$stage_id[ii]])
    if (any(diff(oo) < 0, na.rm=TRUE)) .acr_abort("Mapped crop-model stages move backward in time for at least one case; inspect stage_map/output ordering.")
  }

  rows <- list(); k <- 0L
  expected <- crop@stages$stage_id
  for (key in unique(bycase_key)) {
    ii <- which(bycase_key == key); z <- daily[ii,,drop=FALSE]
    for (j in seq_len(nrow(crop@stages))) {
      sid <- crop@stages$stage_id[j]; hit <- which(z$stage_id == sid)
      k <- k+1L
      rows[[k]] <- tibble::tibble(
        .site_id=z$.site_id[1], sowing_id=z$sowing_id[1], sowing_date=z$sowing_date[1],
        stage_id=sid, label=crop@stages$label[j], order=crop@stages$order[j],
        thermal_start=crop@stages$thermal_start[j], thermal_end=crop@stages$thermal_end[j],
        stage_start=if(length(hit)) min(z$.date[hit]) else as.Date(NA),
        stage_end=if(length(hit)) max(z$.date[hit]) else as.Date(NA),
        achieved=length(hit)>0L, interval_resolved=length(hit)>0L,
        final_tt=NA_real_)
    }
  }
  stages <- tibble::as_tibble(do.call(rbind, rows))
  last_stage <- if (is.null(spec$completion_stage)) expected[length(expected)] else as.character(spec$completion_stage)[1L]
  if (!last_stage %in% expected) .acr_abort("external$completion_stage must be one of crop@stages$stage_id.")
  comp_rows <- lapply(split(seq_len(nrow(stages)), paste(stages$.site_id, stages$sowing_id, sep="\r")), function(ii) {
    z <- stages[ii,,drop=FALSE]
    tibble::tibble(.site_id=z$.site_id[1], sowing_id=z$sowing_id[1], sowing_date=z$sowing_date[1], complete=any(z$stage_id==last_stage & z$achieved))
  })
  completion <- tibble::as_tibble(do.call(rbind, comp_rows))
  if (!isTRUE(allow_incomplete) && any(!completion$complete)) .acr_abort("At least one external crop-model case did not reach the declared completion stage.")

  versions <- list()
  pkg <- switch(spec$model, rwofost="Rwofost", apsim="apsimx", dssat="DSSAT", NULL)
  if (!is.null(pkg) && requireNamespace(pkg, quietly=TRUE)) versions[[pkg]] <- as.character(utils::packageVersion(pkg))
  if (spec$model %in% c("pcse","aquacrop") && requireNamespace("reticulate", quietly=TRUE)) {
    mod <- if(spec$model=="pcse") "pcse" else "aquacrop"
    if (tryCatch(reticulate::py_module_available(mod), error=function(e) FALSE)) {
      versions[[mod]] <- tryCatch(as.character(reticulate::py_to_r(reticulate::import(mod, delay_load=FALSE)$`__version__`)), error=function(e) NA_character_)
    }
  }
  list(stages=stages, daily=daily, completion=completion, model=spec$model, source=spec$source,
       mapping=used, stage_map=spec$stage_map, model_versions=versions, external_hash=.acr_hash(raw), units=spec$units, metadata=spec$metadata)
}
