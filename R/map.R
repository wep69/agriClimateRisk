# Spatial result construction for agriClimateRisk 0.6.0.

.acr_map_metric_table <- function(x, metric) {
  if (!is.character(metric) || length(metric) != 1L || is.na(metric) || !nzchar(metric)) {
    .acr_abort("{.arg metric} must be one non-empty column or metric name.")
  }

  if (is.data.frame(x)) {
    tab <- tibble::as_tibble(x)
    source_class <- "data.frame"
  } else if (inherits(x, "acr_risk")) {
    tab <- x$probability
    source_class <- "acr_risk"
  } else if (inherits(x, "acr_completion")) {
    tab <- x$summary
    source_class <- "acr_completion"
  } else if (inherits(x, "acr_sowing")) {
    tab <- x$candidates
    source_class <- "acr_sowing"
  } else if (inherits(x, "acr_comparison")) {
    tab <- x$aligned
    source_class <- "acr_comparison"
  } else {
    .acr_abort("{.arg x} must be a data frame or a supported agriClimateRisk result.")
  }

  if (!metric %in% names(tab)) {
    .acr_abort("Metric {.val {metric}} is not present in the selected source table.")
  }
  if (!(is.numeric(tab[[metric]]) || is.logical(tab[[metric]]))) {
    .acr_abort("Metric {.val {metric}} must be numeric or logical for spatial mapping.")
  }
  if (!nrow(tab)) .acr_abort("No rows are available for spatial mapping.")
  attr(tab, "acr_source_class") <- source_class
  tab
}

.acr_map_coords <- function(tab) {
  lon <- intersect(c(".lon", "lon", "longitude", "x"), names(tab))
  lat <- intersect(c(".lat", "lat", "latitude", "y"), names(tab))
  if (!length(lon) || !length(lat)) return(NULL)
  c(lon = lon[1], lat = lat[1])
}

.acr_map_join_by <- function(tab, geometry, join_by = NULL) {
  if (!is.null(join_by)) {
    if (!is.character(join_by) || length(join_by) != 1L || !nzchar(join_by)) {
      .acr_abort("{.arg join_by} must be one non-empty column name.")
    }
    if (!join_by %in% names(tab) || !join_by %in% names(geometry)) {
      .acr_abort("Join field {.val {join_by}} must occur in both the result table and geometry.")
    }
    return(join_by)
  }
  candidates <- c(".site_id", "site_id", "geocodigo", "municipio")
  hit <- candidates[candidates %in% names(tab) & candidates %in% names(geometry)]
  if (!length(hit)) .acr_abort("No common spatial identifier was found. Supply {.arg join_by}.")
  hit[1]
}

.acr_map_sf <- function(tab, metric, geometry = NULL, crs = NULL, join_by = NULL, uncertainty = TRUE, chunk_size = NULL) {
  if (!requireNamespace("sf", quietly = TRUE)) {
    .acr_abort("The optional package {.pkg sf} is required for backend='sf'.")
  }

  if (!is.null(geometry)) {
    if (!inherits(geometry, "sf")) .acr_abort("For backend='sf', {.arg geometry} must inherit from 'sf'.")
    by <- .acr_map_join_by(tab, geometry, join_by)
    duplicate_key <- duplicated(tab[[by]]) | duplicated(tab[[by]], fromLast = TRUE)
    if (any(duplicate_key)) {
      .acr_abort("The result table has duplicate spatial keys for {.val {by}}. Aggregate or filter to one metric value per geometry before mapping.")
    }
    attrs <- as.data.frame(tab)
    keep <- unique(c(by, metric, if (isTRUE(uncertainty)) intersect(c("lower", "upper"), names(attrs)) else character()))
    attrs <- attrs[, keep, drop = FALSE]
    idx <- .acr_chunk_match(as.character(geometry[[by]]), as.character(attrs[[by]]), chunk_size = chunk_size)
    layer <- geometry
    layer[[metric]] <- attrs[[metric]][idx]
    for (nm in intersect(c("lower", "upper"), names(attrs))) layer[[nm]] <- attrs[[nm]][idx]
    coverage <- tibble::tibble(
      total_geometries = nrow(layer),
      mapped_geometries = sum(!is.na(layer[[metric]])),
      unmapped_geometries = sum(is.na(layer[[metric]])),
      join_by = by
    )
  } else {
    coords <- .acr_map_coords(tab)
    if (is.null(coords)) .acr_abort("No coordinates were found. Supply an sf geometry or longitude/latitude columns.")
    xy <- tab[, unname(coords), drop = FALSE]
    if (anyNA(xy) || any(!vapply(xy, is.numeric, logical(1)))) .acr_abort("Spatial coordinates must be finite numeric values.")
    if (any(!is.finite(xy[[1]])) || any(!is.finite(xy[[2]]))) .acr_abort("Spatial coordinates must be finite.")
    use_crs <- if (is.null(crs)) 4326 else crs
    layer <- sf::st_as_sf(tab, coords = unname(coords), crs = use_crs, remove = FALSE)
    coverage <- tibble::tibble(
      total_geometries = nrow(layer),
      mapped_geometries = sum(!is.na(layer[[metric]])),
      unmapped_geometries = sum(is.na(layer[[metric]])),
      join_by = NA_character_
    )
  }

  if (!is.null(crs) && !is.na(sf::st_crs(layer))) {
    target <- sf::st_crs(crs)
    if (!is.na(target) && sf::st_crs(layer) != target) layer <- sf::st_transform(layer, target)
  }

  list(layer = layer, coverage = coverage, crs = sf::st_crs(layer)$input)
}

.acr_map_terra <- function(tab, metric, geometry = NULL, crs = NULL, uncertainty = TRUE) {
  if (!requireNamespace("terra", quietly = TRUE)) {
    .acr_abort("The optional package {.pkg terra} is required for backend='terra'.")
  }
  if (!is.null(geometry)) {
    .acr_abort("The current version does not assign tabular results to a supplied SpatRaster by row order. Provide explicit longitude/latitude columns and use method='native_grid'.")
  }
  coords <- .acr_map_coords(tab)
  if (is.null(coords)) .acr_abort("backend='terra' requires longitude/latitude columns for native grid construction.")
  xx <- as.numeric(tab[[coords["lon"]]])
  yy <- as.numeric(tab[[coords["lat"]]])
  val <- as.numeric(tab[[metric]])
  if (any(!is.finite(xx)) || any(!is.finite(yy))) .acr_abort("Spatial coordinates must be finite.")
  key <- paste(format(xx, digits = 15), format(yy, digits = 15), sep = "\r")
  if (anyDuplicated(key)) .acr_abort("Native raster construction requires one result value per coordinate pair.")
  layers <- data.frame(x = xx, y = yy, metric = val)
  names(layers)[3] <- metric
  if (isTRUE(uncertainty)) {
    for (nm in intersect(c("lower", "upper"), names(tab))) layers[[nm]] <- as.numeric(tab[[nm]])
  }
  use_crs <- if (is.null(crs)) "EPSG:4326" else crs
  layer <- tryCatch(
    terra::rast(layers, type = "xyz", crs = use_crs),
    error = function(e) .acr_abort("Coordinates do not define a regular native grid for terra: {conditionMessage(e)}")
  )
  coverage <- tibble::tibble(
    total_cells = terra::ncell(layer),
    mapped_cells = sum(!is.na(terra::values(layer[[1]], mat = FALSE))),
    unmapped_cells = sum(is.na(terra::values(layer[[1]], mat = FALSE))),
    source_points = nrow(tab)
  )
  list(layer = layer, coverage = coverage, crs = terra::crs(layer, proj = TRUE))
}

#' Create an auditable spatial agroclimatic-risk layer
#'
#' Spatializes an already computed metric. Mapping does not recalculate risk,
#' interpolate values by default, or convert missing spatial support into low
#' risk. The current version supports direct point/vector mapping with `sf` and
#' regular native grids with `terra`. The current version also supports optional
#' chunked vector-key matching for large `sf` joins without changing values.
#'
#' @param x A supported agriClimateRisk result or data frame.
#' @param metric Numeric or logical metric column to map.
#' @param geometry Optional `sf` geometry. Supplied `SpatRaster` assignment is
#'   intentionally not performed by row order in the current version.
#' @param method `join` or `native_grid`. `interpolate` is reserved until a
#'   validated interpolation module is available.
#' @param interpolation Must be `NULL` in the current version.
#' @param mask Optional mask reserved for a later raster masking extension.
#' @param crs Optional CRS. Coordinate-only inputs default to EPSG:4326.
#' @param uncertainty Retain `lower` and `upper` columns/layers when available.
#' @param backend `auto`, `sf`, or `terra`.
#' @param ... Optional `join_by` field for `sf` joins and positive integer
#'   `chunk_size` for memory-bounded vector-key matching.
#' @return An S3 `acr_map` object.
#' @export
#' @seealso [climaterisk_probability()], [climaterisk_sowing()]
#'   Extended executable examples are installed in
#'   `inst/examples/climaterisk_map.R`.
#' @references
#'
#'   IPCC (2021). Climate Change 2021: The Physical Science Basis.
#'   Annex VI: Climatic impact-driver and extreme indices. Cambridge
#'   University Press.
#' @examples
#'
#' # Extended examples: inst/examples/climaterisk_map.R
#' d <- read.csv(system.file("extdata",
#'                           "acr_demo_spatial_risk.csv",
#'                           package = "agriClimateRisk"))
#' # sf/terra are optional Suggests; the call is guarded so the
#' # example also runs without them (declared, not silent).
#' if (requireNamespace("sf", quietly = TRUE)) {
#'   m <- climaterisk_map(d, "heat_risk", backend = "sf",
#'                        method = "native_grid")
#'   summary(m)
#' } else {
#'   message("sf not installed; map example skipped (declared).")
#' }
climaterisk_map <- function(
  x,
  metric,
  geometry = NULL,
  method = c("native_grid", "join", "interpolate"),
  interpolation = NULL,
  mask = NULL,
  crs = NULL,
  uncertainty = TRUE,
  backend = c("auto", "terra", "sf"),
  ...
) {
  method <- .acr_match_arg(method, c("native_grid", "join", "interpolate"), "method")
  backend <- .acr_match_arg(backend, c("auto", "terra", "sf"), "backend")
  if (!is.logical(uncertainty) || length(uncertainty) != 1L || is.na(uncertainty)) {
    .acr_abort("{.arg uncertainty} must be one non-missing logical value.")
  }
  if (method == "interpolate" || !is.null(interpolation)) {
    .acr_abort("Spatial interpolation is intentionally disabled in the current version. Mapping must preserve observed/computed spatial support until interpolation methods receive separate validation.")
  }
  if (!is.null(mask)) {
    .acr_abort("Raster masking is reserved for the validated raster extension; {.arg mask} must be NULL in the current version.")
  }
  dots <- list(...)
  unknown <- setdiff(names(dots), c("join_by", "chunk_size"))
  if (length(unknown)) .acr_abort("Unknown spatial options in {.arg ...}: {paste(unknown, collapse=', ')}.")
  join_by <- dots$join_by
  chunk_size <- dots$chunk_size
  if (!is.null(chunk_size)) {
    if (!is.numeric(chunk_size) || length(chunk_size) != 1L || is.na(chunk_size) ||
        !is.finite(chunk_size) || chunk_size < 1 || chunk_size != as.integer(chunk_size)) {
      .acr_abort("{.arg chunk_size} must be NULL or one positive integer.")
    }
    chunk_size <- as.integer(chunk_size)
  }

  tab <- .acr_map_metric_table(x, metric)
  source_class <- attr(tab, "acr_source_class")
  if (backend == "auto") {
    if (!is.null(geometry) && inherits(geometry, "sf")) backend <- "sf"
    else if (method == "join") backend <- "sf"
    else if (method == "native_grid" && requireNamespace("terra", quietly = TRUE)) backend <- "terra"
    else backend <- "sf"
  }
  if (backend == "sf" && method == "native_grid" && is.null(geometry)) {
    method_used <- "coordinate_points"
  } else {
    method_used <- method
  }
  if (backend == "terra" && method != "native_grid") {
    .acr_abort("backend='terra' requires method='native_grid' in the current version.")
  }
  if (backend == "sf") {
    res <- .acr_map_sf(tab, metric, geometry = geometry, crs = crs, join_by = join_by, uncertainty = uncertainty, chunk_size = chunk_size)
  } else {
    res <- .acr_map_terra(tab, metric, geometry = geometry, crs = crs, uncertainty = uncertainty)
  }

  .acr_new_s3(
    "acr_map",
    layer = res$layer,
    metric = metric,
    backend = backend,
    method = method_used,
    uncertainty_retained = isTRUE(uncertainty),
    coverage = res$coverage,
    crs = res$crs,
    source_class = source_class,
    interpolation = "none",
    provenance = .acr_provenance(
      "climaterisk_map",
      .acr_hash(list(source_class = source_class, metric = metric, table = as.data.frame(tab))),
      list(backend = backend, method = method_used, chunk_size = chunk_size)
    )
  )
}

#' @exportS3Method
print.acr_map <- function(x, ...) {
  .acr_compact_print(x, "acr_map", c(
    paste0("metric: ", x$metric),
    paste0("backend: ", x$backend, " | method: ", x$method),
    paste0("source class: ", x$source_class),
    "interpolation: none"
  ))
}

#' @exportS3Method
summary.acr_map <- function(object, ...) object$coverage

#' @exportS3Method
as.data.frame.acr_map <- function(x, row.names = NULL, optional = FALSE, ...) {
  if (inherits(x$layer, "sf")) return(as.data.frame(x$layer, row.names = row.names, optional = optional))
  if (inherits(x$layer, "SpatRaster")) {
    if (!requireNamespace("terra", quietly = TRUE)) .acr_abort("Package {.pkg terra} is required to convert this map to a data frame.")
    return(as.data.frame(x$layer, xy = TRUE, na.rm = FALSE))
  }
  as.data.frame(x$layer, row.names = row.names, optional = optional)
}
