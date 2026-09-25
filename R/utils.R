.acr_abort <- function(message, ..., class = NULL) {
  cli::cli_abort(message, ..., class = class, .envir = parent.frame())
}

.acr_warn <- function(message, ..., class = NULL) {
  cli::cli_warn(message, ..., class = class, .envir = parent.frame())
}

.acr_inform <- function(message, ...) {
  cli::cli_inform(message, ..., .envir = parent.frame())
}

.acr_scalar_chr <- function(x, allow_na = FALSE) {
  is.character(x) && length(x) == 1L &&
    ((allow_na && is.na(x)) || (!is.na(x) && nzchar(x)))
}

.acr_match_arg <- function(x, choices, arg = deparse(substitute(x))) {
  if (length(x) > 1L) x <- x[[1L]]
  if (!is.character(x) || length(x) != 1L || is.na(x) || !x %in% choices) {
    .acr_abort("{.arg {arg}} must be one of: {paste(choices, collapse = ', ')}.")
  }
  x
}

.acr_now <- function() format(Sys.time(), tz = "UTC", usetz = TRUE)

.acr_hash <- function(x) {
  tf <- tempfile(fileext = ".rds")
  on.exit(unlink(tf), add = TRUE)
  saveRDS(x, tf, version = 3)
  unname(tools::md5sum(tf))
}

.acr_pkg_version <- function() {
  tryCatch(as.character(utils::packageVersion("agriClimateRisk")), error = function(e) "1.0.0")
}

.acr_provenance <- function(fun, input_hash = NA_character_, extra = list()) {
  c(list(
    package_version = .acr_pkg_version(),
    `function` = fun,
    timestamp_utc = .acr_now(),
    input_hash = input_hash
  ), extra)
}

.acr_as_date <- function(x, arg = "date") {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXt")) return(as.Date(x, tz = "UTC"))
  out <- suppressWarnings(as.Date(x))
  if (anyNA(out) && any(!is.na(x))) {
    .acr_abort("Could not parse all non-missing values in {.arg {arg}} as dates.")
  }
  out
}

.acr_year <- function(x) as.integer(format(as.Date(x), "%Y"))
.acr_doy <- function(x) as.integer(format(as.Date(x), "%j"))

.acr_date_gaps <- function(dates, calendar = "gregorian") {
  dd <- sort(unique(as.Date(dates)))
  if (length(dd) < 2L) return(integer())
  gaps <- as.integer(diff(dd))
  if (calendar %in% c("noleap", "365_day")) {
    from <- head(dd, -1L); to <- tail(dd, -1L)
    feb_jump <- format(from, "%m-%d") == "02-28" & format(to, "%m-%d") == "03-01" & gaps == 2L
    gaps[feb_jump] <- 1L
  }
  gaps
}

.acr_required_cols <- function(x, cols, context = "input") {
  miss <- setdiff(cols, names(x))
  if (length(miss)) {
    .acr_abort("Missing required columns in {context}: {paste(miss, collapse = ', ')}.")
  }
  invisible(TRUE)
}

.acr_new_s3 <- function(class, ...) {
  structure(list(...), class = c(class, "agriClimateRisk_result"))
}

.acr_is_crop <- function(x) {
  tryCatch(S7::S7_inherits(x, AcrCrop), error = function(e) FALSE)
}

.acr_is_plan <- function(x) {
  tryCatch(S7::S7_inherits(x, AcrPlan), error = function(e) FALSE)
}

.acr_is_hazard <- function(x) {
  tryCatch(S7::S7_inherits(x, AcrHazard), error = function(e) FALSE)
}

.acr_compact_print <- function(x, class_label, lines = character()) {
  cat("<", class_label, ">\n", sep = "")
  if (length(lines)) cat(paste0("  ", lines, collapse = "\n"), "\n", sep = "")
  invisible(x)
}


.acr_recycle_numeric <- function(x, n, arg, allow_null = FALSE, default = NULL) {
  if (is.null(x)) {
    if (allow_null) return(default)
    .acr_abort("{.arg {arg}} cannot be NULL.")
  }
  if (!is.numeric(x) || anyNA(x) || any(!is.finite(x))) .acr_abort("{.arg {arg}} must contain finite numeric values.")
  if (length(x) == 1L) return(rep(as.numeric(x), n))
  if (length(x) == n) return(as.numeric(x))
  .acr_abort("{.arg {arg}} must be scalar or have one value per weather row.")
}

.acr_wilson <- function(k, n, conf = 0.95) {
  if (!is.numeric(k) || !is.numeric(n) || any(n <= 0) || any(k < 0 | k > n)) .acr_abort("Invalid binomial counts for Wilson interval.")
  z <- stats::qnorm(1 - (1 - conf)/2)
  p <- k/n
  den <- 1 + z^2/n
  ctr <- (p + z^2/(2*n))/den
  half <- z * sqrt((p*(1-p)/n) + z^2/(4*n^2))/den
  cbind(lower = pmax(0, ctr-half), upper = pmin(1, ctr+half))
}

.acr_run_groups <- function(flag, break_on_na = TRUE) {
  f <- flag
  if (break_on_na) f[is.na(f)] <- FALSE
  r <- rle(f %in% TRUE)
  ends <- cumsum(r$lengths); starts <- ends-r$lengths+1L
  data.frame(start=starts[r$values], end=ends[r$values], duration=r$lengths[r$values])
}

.acr_stage_join_daily <- function(data, stage) {
  if (is.null(stage)) {
    out <- data
    out$sowing_id <- NA_character_
    out$sowing_date <- as.Date(NA)
    out$stage_id <- NA_character_
    return(out)
  }
  if (!inherits(stage, "acr_stage")) .acr_abort("{.arg stages} must inherit from 'acr_stage'.")
  rows <- list(); k <- 0L
  for (j in seq_len(nrow(stage$stages))) {
    s <- stage$stages[j,]
    if (is.na(s$stage_start) || is.na(s$stage_end)) next
    ii <- which(data$.site_id == s$.site_id & data$.date >= s$stage_start & data$.date <= s$stage_end)
    if (!length(ii)) next
    k <- k + 1L
    z <- data[ii,,drop=FALSE]
    z$sowing_id <- s$sowing_id
    z$sowing_date <- s$sowing_date
    z$stage_id <- s$stage_id
    z$.exposure_start <- s$stage_start
    z$.exposure_end <- s$stage_end
    rows[[k]] <- z
  }
  if (!length(rows)) return(data[FALSE,,drop=FALSE])
  tibble::as_tibble(do.call(rbind, rows))
}


.acr_subset_weather <- function(x, locations = NULL, years = NULL, context = "analysis plan") {
  if (!inherits(x, "acr_weather")) .acr_abort("Internal weather subsetting requires an acr_weather object.")
  d <- x$data
  if (!is.null(locations)) {
    locations <- as.character(locations)
    unknown <- setdiff(locations, unique(d$.site_id))
    if (length(unknown)) .acr_abort("Unknown site IDs in {context}: {paste(unknown, collapse=', ')}.")
    d <- d[d$.site_id %in% locations, , drop = FALSE]
  }
  if (!is.null(years)) {
    yy <- sort(unique(suppressWarnings(as.integer(years))))
    if (anyNA(yy)) .acr_abort("Historical {.arg years_members} must contain calendar years in version 0.6.0.")
    if (length(yy) > 1L && any(diff(yy) != 1L)) .acr_abort("Historical years selected through AcrPlan must be consecutive in version 0.6.0 so thermal phenology is not computed across artificial calendar gaps.")
    d <- d[.acr_year(d$.date) %in% yy, , drop = FALSE]
  }
  if (!nrow(d)) .acr_abort("The {context} filters leave no weather observations.")
  out <- x
  out$data <- d
  out$time$start <- min(d$.date); out$time$end <- max(d$.date); out$time$n_dates <- length(unique(d$.date))
  out$space$site_ids <- unique(d$.site_id); out$space$n_sites <- length(unique(d$.site_id))
  out$hash <- .acr_hash(list(parent=x$hash, locations=locations, years=years, data=d))
  out$provenance <- .acr_provenance("weather_subset", x$hash, list(context=context, locations=locations, years=years))
  out
}


.acr_event_case_table <- function(x, expected_stage_ids = NULL) {
  if (!inherits(x, "acr_event")) .acr_abort("Internal event-case extraction requires an acr_event object.")
  ex <- x$exposure
  if (!nrow(ex)) return(tibble::tibble())
  ex <- ex[ex$valid_exposure %in% TRUE, , drop = FALSE]
  if (!nrow(ex)) return(tibble::tibble())
  if (!"sowing_id" %in% names(ex)) ex$sowing_id <- NA_character_
  if (!"sowing_date" %in% names(ex)) ex$sowing_date <- as.Date(NA)
  if (!"stage_id" %in% names(ex)) ex$stage_id <- NA_character_
  ex$sowing_key <- ifelse(is.na(ex$sowing_date), NA_character_, format(ex$sowing_date, "%m-%d"))
  base_key <- paste(ex$.site_id, ex$year, ifelse(is.na(ex$sowing_id), "", ex$sowing_id), sep = "\r")
  sp <- split(seq_len(nrow(ex)), base_key)
  rows <- lapply(sp, function(ii) {
    z <- ex[ii, , drop = FALSE]
    observed_stages <- unique(stats::na.omit(z$stage_id))
    stage_complete <- is.null(expected_stage_ids) || all(expected_stage_ids %in% observed_stages)
    tibble::tibble(
      .site_id = z$.site_id[1], year = z$year[1], sowing_id = z$sowing_id[1],
      sowing_date = z$sowing_date[1], sowing_key = z$sowing_key[1],
      valid_exposure = all(z$valid_exposure %in% TRUE) && stage_complete
    )
  })
  out <- tibble::as_tibble(do.call(rbind, rows))
  out <- out[out$valid_exposure %in% TRUE, , drop = FALSE]
  if (!nrow(out)) return(out)
  out$occurred <- FALSE
  if (nrow(x$events)) {
    ev <- x$events
    evkey <- paste(ev$.site_id, ev$year, ifelse(is.na(ev$sowing_id), "", ev$sowing_id), sep = "\r")
    outkey <- paste(out$.site_id, out$year, ifelse(is.na(out$sowing_id), "", out$sowing_id), sep = "\r")
    out$occurred <- outkey %in% unique(evkey)
  }
  out$hazard_id <- x$hazard@hazard_id
  out
}

.acr_quantile_summary <- function(draws, conf = 0.95) {
  if (!is.data.frame(draws) || !all(c("metric","value") %in% names(draws))) .acr_abort("Internal uncertainty draws must contain metric and value.")
  alpha <- (1-conf)/2
  keys <- setdiff(names(draws), c("draw","value"))
  if (!length(keys)) keys <- "metric"
  key <- .acr_group_key(draws, keys)
  sp <- split(seq_len(nrow(draws)), key)
  rows <- lapply(sp, function(ii) {
    z <- draws[ii,,drop=FALSE]
    first <- z[1,keys,drop=FALSE]
    vals <- z$value[is.finite(z$value)]
    q <- if(length(vals)) stats::quantile(vals,c(alpha,0.5,1-alpha),names=FALSE,na.rm=TRUE) else rep(NA_real_,3)
    cbind(first, tibble::tibble(n_draws=length(vals), mean=if(length(vals)) mean(vals) else NA_real_, sd=if(length(vals)>1L) stats::sd(vals) else NA_real_, lower=q[1], median=q[2], upper=q[3]))
  })
  tibble::as_tibble(do.call(rbind,rows))
}

.acr_is_scenario_spec <- function(x) {
  tryCatch(S7::S7_inherits(x, AcrScenarioSpec), error = function(e) FALSE)
}

.acr_group_key <- function(data, keys, na_token = "<NA>") {
  if (!is.data.frame(data)) .acr_abort("Internal grouping requires a data frame.")
  if (!length(keys)) return(rep("__all__", nrow(data)))
  .acr_required_cols(data, keys, "grouping data")
  vals <- lapply(data[keys], function(x) {
    y <- as.character(x)
    y[is.na(y)] <- na_token
    y
  })
  do.call(paste, c(vals, sep = "\r"))
}


.acr_runtime_fingerprint <- function() {
  pkgs <- c("S7", "cli", "tibble", "vctrs", "sf", "terra", "qmap", "reticulate", "rmarkdown")
  versions <- vapply(pkgs, function(pkg) {
    if (requireNamespace(pkg, quietly = TRUE)) as.character(utils::packageVersion(pkg)) else NA_character_
  }, character(1))
  list(
    R = as.character(getRversion()),
    platform = R.version$platform,
    os = R.version$os,
    package_versions = versions
  )
}

.acr_chunk_indices <- function(n, chunk_size = NULL) {
  if (!is.numeric(n) || length(n) != 1L || is.na(n) || n < 0 || n != as.integer(n)) {
    .acr_abort("Internal chunking requires a non-negative integer size.")
  }
  n <- as.integer(n)
  if (n == 0L) return(list(integer()))
  if (is.null(chunk_size)) return(list(seq_len(n)))
  if (!is.numeric(chunk_size) || length(chunk_size) != 1L || is.na(chunk_size) ||
      !is.finite(chunk_size) || chunk_size < 1 || chunk_size != as.integer(chunk_size)) {
    .acr_abort("Internal chunk size must be NULL or a positive integer.")
  }
  chunk_size <- as.integer(chunk_size)
  split(seq_len(n), ceiling(seq_len(n) / chunk_size))
}

.acr_chunk_match <- function(x, table, chunk_size = NULL) {
  if (is.null(chunk_size)) return(match(x, table))
  chunks <- .acr_chunk_indices(length(x), chunk_size)
  out <- rep.int(NA_integer_, length(x))
  for (ii in chunks) if (length(ii)) out[ii] <- match(x[ii], table)
  out
}
