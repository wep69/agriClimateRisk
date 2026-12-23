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

# Fase 1 (1.0.0.9001): calibrated binomial interval helpers.
# Wilson is the default interval for a binary probability: exact-enumeration
# coverage at nominal 95% is 0.914-0.979 over n in {5,10,20,30} x
# p in {0.05,...,0.8} (see fase1 simulation report), versus 0.23-0.65 for the
# former percentile bootstrap in the small-p/small-n regime.  k=0 or k=n never
# yields a degenerate [0,0]/[1,1] Wilson interval.
.acr_binom_interval <- function(k, n, conf = 0.95, method = c("wilson", "beta")) {
  method <- match.arg(method)
  if (method == "wilson") return(.acr_wilson(k, n, conf))
  alpha <- (1 - conf) / 2
  cbind(lower = stats::qbeta(alpha, 1 + k, 1 + n - k),
        upper = stats::qbeta(1 - alpha, 1 + k, 1 + n - k))
}

.acr_prob_status <- function(k, n, min_n = 10L) {
  ifelse(n <= 0, "no_valid_exposure",
    ifelse(k <= 0, "zero_events",
      ifelse(k >= n, "all_events",
        ifelse(n < min_n, "small_n", "ok"))))
}

# Preserve the caller's RNG stream: run fun() under `seed`, restore on exit.
.acr_with_seed <- function(seed, fun) {
  had <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  old <- if (had) get(".Random.seed", envir = .GlobalEnv) else NULL
  on.exit({
    if (had) assign(".Random.seed", old, envir = .GlobalEnv)
    else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
      rm(".Random.seed", envir = .GlobalEnv)
  }, add = TRUE)
  set.seed(as.integer(seed))
  fun()
}

.acr_scalar_finite <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x)

# Candidate risk metric columns, excluding uncertainty companions
# (risk_<id>_se/_mc_se/_lower/_upper/_status added in Fase 1).
.acr_risk_metric_cols <- function(nms) {
  z <- grep("^risk_", nms, value = TRUE)
  z[!grepl("_(se|mc_se|lower|upper|status)$", z)]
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
    if (anyNA(yy)) .acr_abort("Historical {.arg years_members} must contain calendar years in the current version.")
    if (length(yy) > 1L && any(diff(yy) != 1L)) .acr_abort("Historical years selected through AcrPlan must be consecutive in the current version so thermal phenology is not computed across artificial calendar gaps.")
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


# One row per valid exposure (site x year x sowing x stage).  Fase 1 fix:
# the former version collapsed stages within a case and marked `occurred`
# when an event happened in ANY stage, so bootstrap/compound estimated
# P(event in some stage) instead of the stage-specific probability reported
# by climaterisk_probability().  Events recorded on invalid exposures never
# count, because only valid exposures enter and matching is per exposure.
.acr_event_case_table <- function(x, expected_stage_ids = NULL) {
  if (!inherits(x, "acr_event")) .acr_abort("Internal event-case extraction requires an acr_event object.")
  ex <- x$exposure
  if (!nrow(ex)) return(tibble::tibble())
  if (!"sowing_id" %in% names(ex)) ex$sowing_id <- NA_character_
  if (!"sowing_date" %in% names(ex)) ex$sowing_date <- as.Date(NA)
  if (!"stage_id" %in% names(ex)) ex$stage_id <- NA_character_
  ex <- ex[ex$valid_exposure %in% TRUE, , drop = FALSE]
  if (!nrow(ex)) return(tibble::tibble())
  if (!is.null(expected_stage_ids)) {
    case_key <- paste(ex$.site_id, ex$year,
                      ifelse(is.na(ex$sowing_id), "", ex$sowing_id), sep = "\r")
    keep <- vapply(split(seq_len(nrow(ex)), case_key), function(ii)
      all(expected_stage_ids %in% unique(stats::na.omit(ex$stage_id[ii]))), logical(1))
    ex <- ex[case_key %in% names(keep)[keep], , drop = FALSE]
    if (!nrow(ex)) return(tibble::tibble())
  }
  out <- tibble::tibble(
    .site_id = ex$.site_id, year = ex$year, sowing_id = ex$sowing_id,
    sowing_date = ex$sowing_date,
    sowing_key = ifelse(is.na(ex$sowing_date), NA_character_, format(ex$sowing_date, "%m-%d")),
    stage_id = ex$stage_id, valid_exposure = TRUE, occurred = FALSE,
    hazard_id = x$hazard@hazard_id)
  if (nrow(x$events)) {
    ev <- x$events
    if (!"sowing_id" %in% names(ev)) ev$sowing_id <- NA_character_
    if (!"stage_id" %in% names(ev)) ev$stage_id <- NA_character_
    norm <- function(v) ifelse(is.na(v), "", as.character(v))
    evkey <- paste(ev$.site_id, ev$year, norm(ev$sowing_id), norm(ev$stage_id), sep = "\r")
    outkey <- paste(out$.site_id, out$year, norm(out$sowing_id), norm(out$stage_id), sep = "\r")
    out$occurred <- outkey %in% unique(evkey)
  }
  out
}

# Summarize draws across the draw/member dimension.  Fase 1 fix: `member`
# (and `draw`) are excluded from grouping keys; the former version grouped by
# member, returning one degenerate row per ensemble member (n_draws=1,
# sd=NA).  `mc_se` is the Monte Carlo / finite-draw standard error of the
# reported mean, sd/sqrt(n_draws); it is not the sampling SE of the estimand.
.acr_quantile_summary <- function(draws, conf = 0.95) {
  if (!is.data.frame(draws) || !all(c("metric","value") %in% names(draws))) .acr_abort("Internal uncertainty draws must contain metric and value.")
  alpha <- (1-conf)/2
  keys <- setdiff(names(draws), c("draw","value","member"))
  if (!length(keys)) keys <- "metric"
  key <- .acr_group_key(draws, keys)
  sp <- split(seq_len(nrow(draws)), key)
  rows <- lapply(sp, function(ii) {
    z <- draws[ii,,drop=FALSE]
    first <- z[1,keys,drop=FALSE]
    vals <- z$value[is.finite(z$value)]
    q <- if(length(vals)) stats::quantile(vals,c(alpha,0.5,1-alpha),names=FALSE,na.rm=TRUE) else rep(NA_real_,3)
    sdv <- if(length(vals)>1L) stats::sd(vals) else NA_real_
    cbind(first, tibble::tibble(
      n_draws=length(vals),
      mean=if(length(vals)) mean(vals) else NA_real_, sd=sdv,
      mc_se=if(length(vals)>1L) sdv/sqrt(length(vals)) else NA_real_,
      lower=q[1], median=q[2], upper=q[3],
      min=if(length(vals)) min(vals) else NA_real_,
      max=if(length(vals)) max(vals) else NA_real_,
      degenerate=length(vals) <= 1L || !is.finite(sdv) || sdv == 0))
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
