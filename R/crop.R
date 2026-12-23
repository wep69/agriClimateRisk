.acr_stage_table <- function(stages) {
  if (is.data.frame(stages)) st <- as.data.frame(stages, stringsAsFactors = FALSE)
  else if (is.list(stages) && length(stages) && all(vapply(stages, is.list, logical(1)))) {
    keys <- unique(unlist(lapply(stages, names), use.names = FALSE))
    rows <- lapply(stages, function(z) {
      row <- lapply(keys, function(k) if (!is.null(z[[k]])) z[[k]] else NA)
      names(row) <- keys
      as.data.frame(row, stringsAsFactors = FALSE)
    })
    st <- do.call(rbind, rows)
  } else .acr_abort("{.arg stages} must be a data frame or a list of stage lists.")

  if (!"stage_id" %in% names(st)) .acr_abort("{.arg stages} must contain 'stage_id'.")
  if (!"label" %in% names(st)) st$label <- st$stage_id
  if (!"order" %in% names(st)) st$order <- seq_len(nrow(st))
  if (!"thermal_end" %in% names(st)) .acr_abort("{.arg stages} must contain 'thermal_end'.")
  st$thermal_end <- as.numeric(st$thermal_end)
  if (!"thermal_start" %in% names(st)) st$thermal_start <- c(0, head(st$thermal_end, -1L))
  st$thermal_start <- as.numeric(st$thermal_start)
  st$order <- as.integer(st$order)
  st$stage_id <- as.character(st$stage_id); st$label <- as.character(st$label)
  st <- st[order(st$order), c("stage_id", "label", "order", "thermal_start", "thermal_end"), drop = FALSE]
  rownames(st) <- NULL
  st
}

#' Define a validated crop or cultivar
#'
#' @param name Crop name.
#' @param cultivar Cultivar or genotype label.
#' @param crop_id Stable crop identifier. Generated from name/cultivar if omitted.
#' @param stages Ordered stage table/list with `stage_id` and `thermal_end`.
#' @param thermal Thermal-time parameters, including `tbase` and optionally `tupper`.
#' @param photoperiod,vernalization,chill,water Optional future-compatible process specifications.
#' @param vulnerability Stage-specific vulnerability metadata.
#' @param source Reference/provenance for crop parameters.
#' @param metadata Additional metadata.
#' @param validate Run S7 validation.
#' @return An S7 `AcrCrop` object.
#' @usage
#' climaterisk_crop(
#'   name,
#'   cultivar = NA_character_,
#'   crop_id = NULL,
#'   stages,
#'   thermal = list(),
#'   photoperiod = list(),
#'   vernalization = list(),
#'   chill = list(),
#'   water = list(),
#'   vulnerability = list(),
#'   source = NA_character_,
#'   metadata = list(),
#'   validate = TRUE
#' )
#' @export
#' @seealso [AcrCrop()], [climaterisk_stage()], [climaterisk_plan()]
#'   Extended executable examples are installed in
#'   `inst/examples/climaterisk_crop.R`.
#' @references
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
#' crop@stages
climaterisk_crop <- function(
  name,
  cultivar = NA_character_,
  crop_id = NULL,
  stages,
  thermal = list(),
  photoperiod = list(),
  vernalization = list(),
  chill = list(),
  water = list(),
  vulnerability = list(),
  source = NA_character_,
  metadata = list(),
  validate = TRUE
) {
  if (!.acr_scalar_chr(name)) .acr_abort("{.arg name} must be one non-empty string.")
  if (length(cultivar) != 1L) .acr_abort("{.arg cultivar} must have length 1.")
  cultivar <- as.character(cultivar)
  if (is.null(crop_id)) {
    id <- paste(c(name, if (!is.na(cultivar) && nzchar(cultivar)) cultivar), collapse = "_")
    id_ascii <- iconv(id, to = "ASCII//TRANSLIT")
    if (!is.na(id_ascii)) id <- id_ascii
    crop_id <- gsub("[^a-z0-9]+", "_", tolower(id))
    crop_id <- gsub("(^_|_$)", "", crop_id)
  }
  st <- .acr_stage_table(stages)
  if (is.null(thermal$tbase)) thermal$tbase <- 0
  if (is.null(thermal$tupper)) thermal$tupper <- Inf
  obj <- AcrCrop(
    crop_id = as.character(crop_id), name = name, cultivar = cultivar,
    stages = st, thermal = thermal, photoperiod = photoperiod,
    vernalization = vernalization, chill = chill, water = water,
    vulnerability = vulnerability, source = as.character(source), metadata = metadata
  )
  if (isTRUE(validate)) S7::validate(obj)
  obj
}
