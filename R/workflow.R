# Auditable workflow orchestration for agriClimateRisk 1.0.0.

.acr_workflow_args <- function(dots, name) {
  key <- paste0(name, "_args")
  x <- dots[[key]]
  if (is.null(x)) return(list())
  if (!is.list(x)) .acr_abort("{.arg {key}} supplied through ... must be a list.")
  x
}


.acr_workflow_reject_reserved <- function(args, reserved, step) {
  bad <- intersect(names(args), reserved)
  if (length(bad)) {
    .acr_abort("Workflow {.val {step}} settings cannot override plan-controlled arguments: {paste(bad, collapse=', ')}.")
  }
  invisible(TRUE)
}

.acr_workflow_flags <- function(...) {
  z <- list(...)
  bad <- names(z)[!vapply(z, function(x) is.logical(x) && length(x) == 1L && !is.na(x), logical(1))]
  if (length(bad)) .acr_abort("Workflow step flags must be one non-missing logical value: {paste(bad, collapse=', ')}.")
  z
}

.acr_workflow_cache_dir <- function(path = NULL) {
  if (is.null(path)) path <- tools::R_user_dir("agriClimateRisk", which = "cache")
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)) {
    .acr_abort("{.arg cache_dir} must be NULL or one non-empty path.")
  }
  path
}

.acr_workflow_cache_key <- function(plan, flags, dots, seed) {
  ph <- plan@metadata$plan_hash
  if (is.null(ph) || !.acr_scalar_chr(ph)) ph <- .acr_hash(plan)
  .acr_hash(list(
    package_version = .acr_pkg_version(),
    plan_hash = ph,
    flags = flags,
    step_args = dots[setdiff(names(dots), "cache_dir")],
    seed = seed
  ))
}

.acr_workflow_cache_read <- function(path, key) {
  file <- file.path(path, paste0("workflow_", key, ".rds"))
  if (!file.exists(file)) return(NULL)
  obj <- tryCatch(readRDS(file), error = function(e) NULL)
  if (!inherits(obj, "acr_workflow")) return(NULL)
  if (is.null(obj$cache$key) || !identical(obj$cache$key, key)) return(NULL)
  obj$cache$hit <- TRUE
  obj$cache$file <- file
  obj$provenance$cache_retrieved_utc <- .acr_now()
  obj
}

.acr_workflow_cache_write <- function(object, path, key) {
  if (!dir.exists(path)) {
    ok <- dir.create(path, recursive = TRUE, showWarnings = FALSE)
    if (!ok && !dir.exists(path)) .acr_abort("Could not create workflow cache directory {.path {path}}.")
  }
  file <- file.path(path, paste0("workflow_", key, ".rds"))
  tmp <- tempfile(pattern = "acr_workflow_", tmpdir = path, fileext = ".rds")
  on.exit(unlink(tmp), add = TRUE)
  saveRDS(object, tmp, version = 3)
  if (file.exists(file)) unlink(file)
  if (!file.rename(tmp, file)) {
    ok <- file.copy(tmp, file, overwrite = TRUE)
    if (!ok) .acr_abort("Could not write workflow cache file {.path {file}}.")
  }
  file
}

.acr_workflow_source_for_map <- function(results, map_args) {
  if (!is.null(map_args$object)) return(map_args$object)
  source <- map_args$source
  if (is.null(source)) {
    candidates <- c("sowing", "completion", "indices", "stage")
    source <- candidates[candidates %in% names(results)][1]
  }
  if (is.null(source) || is.na(source)) {
    .acr_abort("Spatial workflow step requires map_args$object or an available named result source.")
  }
  if (identical(source, "probability")) {
    hid <- map_args$hazard_id
    if (is.null(hid) || !hid %in% names(results$probability)) {
      .acr_abort("map_args$source='probability' requires map_args$hazard_id matching a computed hazard.")
    }
    return(results$probability[[hid]])
  }
  if (identical(source, "extremes")) {
    hid <- map_args$hazard_id
    if (is.null(hid) || !hid %in% names(results$extremes)) {
      .acr_abort("map_args$source='extremes' requires map_args$hazard_id matching a computed hazard.")
    }
    return(results$extremes[[hid]])
  }
  if (!source %in% names(results)) .acr_abort("Unknown map workflow result source {.val {source}}.")
  results[[source]]
}

#' Execute an auditable agriClimateRisk workflow
#'
#' Runs selected public analysis layers from an [AcrPlan] while preserving every
#' intermediate result. The current version is a sequential orchestrator: it does not
#' hide scientific choices, infer soil parameters, or silently run scenario
#' members that are not present in the plan.
#'
#' @param plan S7 `AcrPlan`.
#' @param stages Execute phenology.
#' @param indices Execute climate/agrometeorological indices.
#' @param extremes Execute each hazard in `plan@hazards`.
#' @param probability Summarize event probabilities for computed hazards.
#' @param completion Execute crop-cycle completion.
#' @param sowing Execute sowing-window analysis.
#' @param compound Execute empirical compound-event analysis.
#' @param uncertainty Execute uncertainty propagation on an explicitly selected
#'   or automatically selected computed object.
#' @param map Execute a spatialization step.
#' @param cache Use a validated RDS cache keyed by plan, workflow settings,
#'   package version, and seed.
#' @param seed Optional workflow seed. If `NULL`, `plan@seed` is used.
#' @param ... Named step-specific lists: `stage_args`, `indices_args`,
#'   `balance_args`, `extremes_args`, `probability_args`, `completion_args`,
#'   `sowing_args`, `compound_args`, `uncertainty_args`, `map_args`; optional
#'   `cache_dir` and positive integer `chunk_size`.
#' @return An S3 `acr_workflow` containing plan, dependency graph, intermediate
#'   results, timings, warnings, cache metadata, and provenance.
#' @export
#' @seealso [climaterisk_plan()], [climaterisk_report()], [climaterisk_doctor()]
#'   Extended executable examples are installed in
#'   `inst/examples/climaterisk_workflow.R`.
#' @references
#'
#'   Pereira, W. E. and Pereira Martinez, M. H. (2026).
#'   agriClimateRisk: Stage-Aware Agroclimatic Risk Analysis for Crops.
#'   R package version 1.2.0 (see DESCRIPTION and NEWS).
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
#'                          sowing_dates = c("01-15", "02-01"))
#' flow <- climaterisk_workflow(plan, completion = TRUE,
#'                              probability = TRUE)
#' names(flow$results)
climaterisk_workflow <- function(
  plan,
  stages = TRUE,
  indices = TRUE,
  extremes = TRUE,
  probability = TRUE,
  completion = FALSE,
  sowing = FALSE,
  compound = FALSE,
  uncertainty = FALSE,
  map = FALSE,
  cache = FALSE,
  seed = NULL,
  ...
) {
  if (!.acr_is_plan(plan)) .acr_abort("{.arg plan} must be an AcrPlan.")
  flags <- .acr_workflow_flags(
    stages = stages, indices = indices, extremes = extremes,
    probability = probability, completion = completion, sowing = sowing,
    compound = compound, uncertainty = uncertainty, map = map
  )
  if (!is.logical(cache) || length(cache) != 1L || is.na(cache)) .acr_abort("{.arg cache} must be one non-missing logical value.")

  dots <- list(...)
  allowed <- c(
    "stage_args", "indices_args", "balance_args", "extremes_args",
    "probability_args", "completion_args", "sowing_args", "compound_args",
    "uncertainty_args", "map_args", "cache_dir", "chunk_size"
  )
  unknown <- setdiff(names(dots), allowed)
  if (length(unknown)) .acr_abort("Unknown workflow options in {.arg ...}: {paste(unknown, collapse=', ')}.")
  chunk_size <- dots$chunk_size
  if (!is.null(chunk_size)) {
    if (!is.numeric(chunk_size) || length(chunk_size) != 1L || is.na(chunk_size) ||
        !is.finite(chunk_size) || chunk_size < 1 || chunk_size != as.integer(chunk_size)) {
      .acr_abort("{.arg chunk_size} must be NULL or one positive integer.")
    }
    chunk_size <- as.integer(chunk_size)
  }

  if (is.null(seed)) seed <- plan@seed
  if (!is.null(seed)) {
    if (!is.numeric(seed) || length(seed) != 1L || is.na(seed) || !is.finite(seed) ||
        seed < 0 || seed > .Machine$integer.max || seed != as.integer(seed)) {
      .acr_abort("{.arg seed} must be NULL or one non-negative integer-compatible value.")
    }
    seed <- as.integer(seed)
    set.seed(seed)
  }

  if (isTRUE(probability) && !isTRUE(extremes)) .acr_abort("{.arg probability}=TRUE requires {.arg extremes}=TRUE.")
  if (isTRUE(compound) && !isTRUE(extremes)) .acr_abort("{.arg compound}=TRUE requires {.arg extremes}=TRUE.")
  if (isTRUE(compound) && length(plan@hazards) < 2L) .acr_abort("Compound workflow analysis requires at least two hazards in the plan.")
  if ((isTRUE(stages) || isTRUE(completion) || isTRUE(sowing)) && is.null(plan@crop)) {
    .acr_abort("The requested workflow steps require plan@crop.")
  }
  if ((isTRUE(stages) || isTRUE(completion) || isTRUE(sowing)) && is.null(plan@sowing_dates)) {
    .acr_abort("The requested workflow steps require plan@sowing_dates.")
  }
  if (isTRUE(sowing) && length(plan@sowing_dates) < 2L) .acr_abort("Sowing workflow analysis requires at least two candidate sowing dates.")

  cache_dir <- .acr_workflow_cache_dir(dots$cache_dir)
  cache_key <- .acr_workflow_cache_key(plan, flags, dots, seed)
  if (isTRUE(cache)) {
    hit <- .acr_workflow_cache_read(cache_dir, cache_key)
    if (!is.null(hit)) return(hit)
  }

  weather <- .acr_subset_weather(
    plan@weather, locations = plan@locations, years = plan@years_members,
    context = "climaterisk_workflow"
  )
  results <- list(weather = weather)
  warning_rows <- list()
  timing_rows <- list()
  graph_rows <- list()
  kw <- kt <- kg <- 0L

  run_step <- function(name, dependencies, expr) {
    t0 <- proc.time()[["elapsed"]]
    val <- withCallingHandlers(
      tryCatch(force(expr), error = function(e) {
        .acr_abort("Workflow step {.val {name}} failed: {conditionMessage(e)}")
      }),
      warning = function(w) {
        kw <<- kw + 1L
        warning_rows[[kw]] <<- tibble::tibble(
          step = name, message = conditionMessage(w), class = class(w)[1]
        )
      }
    )
    elapsed <- proc.time()[["elapsed"]] - t0
    kt <<- kt + 1L
    timing_rows[[kt]] <<- tibble::tibble(
      step = name, elapsed_seconds = as.numeric(elapsed),
      object_bytes = as.numeric(utils::object.size(val))
    )
    kg <<- kg + 1L
    graph_rows[[kg]] <<- tibble::tibble(
      step = name, dependencies = paste(dependencies, collapse = ";"),
      status = "completed", object_class = paste(class(val), collapse = "/")
    )
    val
  }

  if (isTRUE(stages)) {
    a <- .acr_workflow_args(dots, "stage")
    .acr_workflow_reject_reserved(a, c("x","crop","sowing_date"), "stage")
    results$stage <- run_step("stage", "weather", do.call(
      climaterisk_stage,
      c(list(x = weather, crop = plan@crop, sowing_date = plan@sowing_dates), a)
    ))
  }

  if (isTRUE(indices)) {
    a <- .acr_workflow_args(dots, "indices")
    .acr_workflow_reject_reserved(a, c("x","crop","stage"), "indices")
    if (is.null(a$crop) && !is.null(plan@crop)) a$crop <- plan@crop
    if (is.null(a$stage) && identical(a$by, "stage") && !is.null(results$stage)) a$stage <- results$stage
    results$indices <- run_step("indices", "weather", do.call(
      climaterisk_indices, c(list(x = weather), a)
    ))
  }

  water_hazards <- vapply(plan@hazards, function(h) h@type %in% c("water_deficit", "water_excess"), logical(1))
  need_balance <- any(water_hazards) && (isTRUE(extremes) || isTRUE(sowing))
  if (need_balance && is.null(plan@crop)) .acr_abort("Water-balance hazards require plan@crop as well as explicit soil parameters.")
  if (need_balance) {
    a <- .acr_workflow_args(dots, "balance")
    .acr_workflow_reject_reserved(a, c("x","crop"), "balance")
    if (is.null(a$soil)) .acr_abort("Water-balance hazards require balance_args$soil in climaterisk_workflow().")
    soil <- a$soil
    a$soil <- NULL
    results$balance <- run_step("balance", "weather;crop", do.call(
      climaterisk_balance,
      c(list(x = weather, crop = plan@crop, soil = soil), a)
    ))
  }

  if (isTRUE(extremes)) {
    if (!length(plan@hazards)) .acr_abort("No hazards are stored in the plan for extremes analysis.")
    ea <- .acr_workflow_args(dots, "extremes")
    .acr_workflow_reject_reserved(ea, c("x","hazard","crop","stages"), "extremes")
    idx_chunks <- .acr_chunk_indices(length(plan@hazards), chunk_size)
    evs <- list()
    for (chunk in idx_chunks) {
      for (i in chunk) {
        h <- plan@hazards[[i]]
        src <- if (h@type %in% c("water_deficit", "water_excess")) results$balance else weather
        args <- c(list(x = src, hazard = h, crop = plan@crop), ea)
        if (isTRUE(stages) && !is.null(results$stage)) args$stages <- .acr_filter_stage_for_hazard(results$stage, h)
        evs[[h@hazard_id]] <- run_step(
          paste0("extremes:", h@hazard_id),
          if (h@type %in% c("water_deficit", "water_excess")) "balance" else if (isTRUE(stages)) "weather;stage" else "weather",
          do.call(climaterisk_extremes, args)
        )
      }
    }
    results$extremes <- evs
  }

  if (isTRUE(probability)) {
    pa <- .acr_workflow_args(dots, "probability")
    .acr_workflow_reject_reserved(pa, "x", "probability")
    if (is.null(pa$group_by)) pa$group_by <- c("hazard_id","stage_id",".site_id","sowing_key")
    prs <- list()
    for (hid in names(results$extremes)) {
      prs[[hid]] <- run_step(
        paste0("probability:", hid), paste0("extremes:", hid),
        do.call(climaterisk_probability, c(list(x = results$extremes[[hid]]), pa))
      )
    }
    results$probability <- prs
  }

  if (isTRUE(completion)) {
    ca <- .acr_workflow_args(dots, "completion")
    .acr_workflow_reject_reserved(ca, c("x","crop","sowing_dates"), "completion")
    results$completion <- run_step(
      "completion", "weather;crop",
      do.call(climaterisk_completion, c(list(
        x = weather, crop = plan@crop, sowing_dates = plan@sowing_dates
      ), ca))
    )
  }

  if (isTRUE(sowing)) {
    sa <- .acr_workflow_args(dots, "sowing")
    .acr_workflow_reject_reserved(sa, c("x","crop","hazards","sowing_dates"), "sowing")
    if (is.null(sa$uncertainty) && !is.null(plan@uncertainty)) sa$uncertainty <- plan@uncertainty
    results$sowing <- run_step(
      "sowing", "weather;crop;hazards",
      do.call(climaterisk_sowing, c(list(
        x = weather, crop = plan@crop, hazards = plan@hazards,
        sowing_dates = plan@sowing_dates
      ), sa))
    )
  }

  if (isTRUE(compound)) {
    ca <- .acr_workflow_args(dots, "compound")
    .acr_workflow_reject_reserved(ca, "x", "compound")
    results$compound <- run_step(
      "compound", paste0("extremes:", names(results$extremes), collapse = ";"),
      do.call(climaterisk_compound, c(list(x = unname(results$extremes)), ca))
    )
  }

  if (isTRUE(uncertainty)) {
    ua <- .acr_workflow_args(dots, "uncertainty")
    target <- ua$object
    ua$object <- NULL
    if (is.null(target)) {
      if (!is.null(results$sowing)) target <- results$sowing
      else if (!is.null(results$completion)) target <- results$completion
      else if (!is.null(results$compound)) target <- results$compound
      else if (!is.null(results$probability) && length(results$probability)) target <- results$probability[[1L]]
      else if (!is.null(results$extremes) && length(results$extremes)) target <- results$extremes[[1L]]
      else .acr_abort("No computed object is available for the uncertainty workflow step; supply uncertainty_args$object.")
    }
    if (is.null(ua$seed) && !is.null(seed)) ua$seed <- seed
    if (!is.null(plan@uncertainty)) {
      for (nm in setdiff(names(plan@uncertainty), "object")) {
        if (is.null(ua[[nm]])) ua[[nm]] <- plan@uncertainty[[nm]]
      }
    }
    results$uncertainty <- run_step(
      "uncertainty", "selected result",
      do.call(climaterisk_uncertainty, c(list(object = target), ua))
    )
  }

  if (isTRUE(map)) {
    ma <- .acr_workflow_args(dots, "map")
    target <- .acr_workflow_source_for_map(results, ma)
    ma$object <- ma$source <- ma$hazard_id <- NULL
    if (is.null(ma$metric)) .acr_abort("Spatial workflow step requires map_args$metric.")
    results$map <- run_step(
      "map", "selected result",
      do.call(climaterisk_map, c(list(x = target), ma))
    )
  }

  timings <- if (length(timing_rows)) tibble::as_tibble(do.call(rbind, timing_rows)) else tibble::tibble()
  warnings <- if (length(warning_rows)) tibble::as_tibble(do.call(rbind, warning_rows)) else tibble::tibble()
  graph <- if (length(graph_rows)) tibble::as_tibble(do.call(rbind, graph_rows)) else tibble::tibble()
  total_seconds <- if (nrow(timings)) sum(timings$elapsed_seconds) else 0

  obj <- .acr_new_s3(
    "acr_workflow",
    plan = plan,
    graph = graph,
    results = results,
    timings = timings,
    warnings = warnings,
    performance = list(
      total_elapsed_seconds = total_seconds,
      peak_object_bytes_not_measured = TRUE,
      chunk_size = chunk_size,
      execution = "sequential"
    ),
    cache = list(
      enabled = isTRUE(cache), hit = FALSE, key = cache_key,
      directory = if (isTRUE(cache)) cache_dir else NULL, file = NULL
    ),
    provenance = .acr_provenance(
      "climaterisk_workflow",
      plan@metadata$plan_hash,
      list(seed = seed, runtime = .acr_runtime_fingerprint())
    )
  )

  if (isTRUE(cache)) {
    obj$cache$file <- .acr_workflow_cache_write(obj, cache_dir, cache_key)
  }
  obj
}

#' @exportS3Method
print.acr_workflow <- function(x, ...) {
  .acr_compact_print(x, "acr_workflow", c(
    paste0("steps completed: ", nrow(x$graph)),
    paste0("intermediate objects: ", length(x$results)),
    paste0("warnings captured: ", nrow(x$warnings)),
    paste0("cache: ", if (isTRUE(x$cache$hit)) "hit" else if (isTRUE(x$cache$enabled)) "written/miss" else "disabled")
  ))
}

#' @exportS3Method
summary.acr_workflow <- function(object, ...) {
  object$timings
}

#' @exportS3Method
as.data.frame.acr_workflow <- function(x, row.names = NULL, optional = FALSE, ...) {
  as.data.frame(x$graph, row.names = row.names, optional = optional)
}
