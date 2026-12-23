# ZARC interoperability for agriClimateRisk 0.6.0.
#
# The official data dictionary describes crop, season, crop/cycle/soil codes,
# IBGE geocode, UF, municipality, management, climate, ordinance and dec1-dec36.
# agriClimateRisk imports and compares these records but never labels package
# calculations as official ZARC.

.acr_zarc_official_registry <- function() {
  tibble::tibble(
    season = "2026/2027",
    resource_id = "139e5a60-1f43-4cc8-aeab-a35dbbf816c0",
    url = "https://dados.agricultura.gov.br/dataset/6d3d141c-885e-41a4-ab7f-dc8ff323b96f/resource/139e5a60-1f43-4cc8-aeab-a35dbbf816c0/download/dados-abertos-tabua-de-risco-safra-2026-2027.csv",
    license = "Creative Commons Attribution",
    publisher = "Ministerio da Agricultura e Pecuaria - MAPA",
    dataset = "Zoneamento Agricola de Risco Climatico (ZARC) - Tabua de Risco"
  )
}

.acr_zarc_clean_name <- function(x) {
  x <- gsub("^\ufeff", "", x)
  y <- iconv(x, from = "", to = "ASCII//TRANSLIT")
  y[is.na(y)] <- x[is.na(y)]
  y <- tolower(y)
  gsub("[^a-z0-9]+", "_", y)
}


.acr_zarc_read_csv <- function(path) {
  first <- readLines(path, n = 1L, warn = FALSE, encoding = "UTF-8")
  if (!length(first)) .acr_abort("ZARC CSV is empty.")
  n_semicolon <- lengths(regmatches(first, gregexpr(";", first, fixed = TRUE)))
  n_comma <- lengths(regmatches(first, gregexpr(",", first, fixed = TRUE)))
  # gregexpr returns a -1 match for no occurrence; correct the count.
  if (!grepl(";", first, fixed = TRUE)) n_semicolon <- 0L
  if (!grepl(",", first, fixed = TRUE)) n_comma <- 0L
  if (n_semicolon > n_comma) {
    utils::read.csv2(path, check.names = FALSE, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
  } else {
    utils::read.csv(path, check.names = FALSE, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
  }
}

.acr_zarc_schema <- function() {
  c(
    nome_cultura = "Nome_cultura",
    safraini = "SafraIni",
    safrafin = "SafraFin",
    cod_cultura = "Cod_Cultura",
    cod_ciclo = "Cod_Ciclo",
    cod_solo = "Cod_Solo",
    geocodigo = "geocodigo",
    uf = "UF",
    municipio = "municipio",
    cod_outros_manejos = "Cod_Outros_Manejos",
    nome_outros_manejos = "Nome_Outros_Manejos",
    cod_clima = "Cod_Clima",
    nome_clima = "Nome_Clima",
    cod_munic = "Cod_Munic",
    cod_meso = "Cod_Meso",
    cod_micro = "Cod_Micro",
    portaria = "Portaria"
  )
}

.acr_zarc_standardize <- function(data) {
  if (!is.data.frame(data) || !nrow(data)) .acr_abort("ZARC input must be a non-empty tabular data set.")
  original <- names(data)
  clean <- .acr_zarc_clean_name(original)
  if (anyDuplicated(clean)) .acr_abort("ZARC input contains column names that become duplicated after normalization.")
  names(data) <- clean
  required <- c("nome_cultura", "safraini", "safrafin", "cod_cultura", "cod_ciclo",
                "cod_solo", "geocodigo", "uf", "municipio", "portaria")
  miss <- setdiff(required, names(data))
  if (length(miss)) .acr_abort("ZARC input is missing required official-schema columns: {paste(miss, collapse=', ')}.")
  dec <- paste0("dec", 1:36)
  miss_dec <- setdiff(dec, names(data))
  if (length(miss_dec)) .acr_abort("ZARC input must contain all planting-period fields dec1 through dec36.")
  data$geocodigo <- as.character(data$geocodigo)
  data$uf <- toupper(trimws(as.character(data$uf)))
  data$municipio <- trimws(as.character(data$municipio))
  data$nome_cultura <- trimws(as.character(data$nome_cultura))
  data
}

.acr_zarc_norm_text <- function(x) {
  y <- iconv(as.character(x), from = "", to = "ASCII//TRANSLIT")
  y[is.na(y)] <- as.character(x)[is.na(y)]
  tolower(trimws(y))
}

.acr_zarc_filter <- function(z, crop = NULL, uf = NULL, municipality = NULL,
                             soil_class = NULL, cycle_group = NULL, season = NULL) {
  keep <- rep(TRUE, nrow(z))
  if (!is.null(crop)) {
    cval <- .acr_zarc_norm_text(crop)
    by_name <- .acr_zarc_norm_text(z$nome_cultura) %in% cval
    by_code <- as.character(z$cod_cultura) %in% as.character(crop)
    keep <- keep & (by_name | by_code)
  }
  if (!is.null(uf)) keep <- keep & toupper(z$uf) %in% toupper(as.character(uf))
  if (!is.null(municipality)) keep <- keep & .acr_zarc_norm_text(z$municipio) %in% .acr_zarc_norm_text(municipality)
  if (!is.null(soil_class)) {
    s <- toupper(as.character(soil_class))
    soil_code <- c(ARENOSO="1", TEXTURA_MEDIA="2", ARGILOSO="3",
                   AD1="11", AD2="12", AD3="13", AD4="14", AD5="15", AD6="16")
    s_clean <- toupper(gsub("[^A-Za-z0-9]+", "_", iconv(s, to = "ASCII//TRANSLIT")))
    target <- ifelse(s_clean %in% names(soil_code), soil_code[s_clean], as.character(soil_class))
    keep <- keep & as.character(z$cod_solo) %in% target
  }
  if (!is.null(cycle_group)) {
    g <- toupper(trimws(as.character(cycle_group)))
    cycle_code <- c(
      "PERENE"="13", "SEMIPERENE"="19", "GRUPO I"="20", "GRUPO II"="21",
      "GRUPO III"="22", "GRUPO IV"="24", "GRUPO V"="25", "GRUPO VI"="26"
    )
    target <- ifelse(g %in% names(cycle_code), cycle_code[g], as.character(cycle_group))
    keep <- keep & as.character(z$cod_ciclo) %in% target
  }
  if (!is.null(season)) {
    if (!is.character(season) || length(season) != 1L || !grepl("^[0-9]{4}/[0-9]{4}$", season)) {
      .acr_abort("{.arg season} must use YYYY/YYYY.")
    }
    yy <- as.integer(strsplit(season, "/", fixed = TRUE)[[1]])
    keep <- keep & suppressWarnings(as.integer(z$safraini)) == yy[1] &
      suppressWarnings(as.integer(z$safrafin)) == yy[2]
  }
  z[keep, , drop = FALSE]
}

.acr_zarc_long <- function(z) {
  dec <- paste0("dec", 1:36)
  base_cols <- setdiff(names(z), dec)
  rows <- vector("list", nrow(z))
  for (i in seq_len(nrow(z))) {
    values <- as.character(unlist(z[i, dec, drop = FALSE], use.names = FALSE))
    values[values %in% c("", "NA", "NaN", "NULL")] <- NA_character_
    numeric_risk <- suppressWarnings(as.numeric(gsub("[^0-9.]+", "", values)))
    numeric_risk[!numeric_risk %in% c(20, 30, 40, 50)] <- NA_real_
    listed <- !is.na(values)
    rows[[i]] <- cbind(
      z[rep(i, 36), base_cols, drop = FALSE],
      tibble::tibble(
        decendio = 1:36,
        risk_class_raw = values,
        risk_percent = numeric_risk,
        zarc_listed = listed
      )
    )
  }
  tibble::as_tibble(do.call(rbind, rows))
}

.acr_decendio_from_key <- function(x) {
  if (!is.character(x)) .acr_abort("Sowing keys must be character MM-DD values.")
  ok <- grepl("^[0-1][0-9]-[0-3][0-9]$", x)
  if (any(!ok)) .acr_abort("Sowing keys must use MM-DD.")
  mm <- as.integer(substr(x, 1, 2))
  dd <- as.integer(substr(x, 4, 5))
  if (any(mm < 1 | mm > 12 | dd < 1 | dd > 31)) .acr_abort("Invalid MM-DD sowing key.")
  third <- ifelse(dd <= 10, 1L, ifelse(dd <= 20, 2L, 3L))
  (mm - 1L) * 3L + third
}

.acr_zarc_compare_sowing <- function(zarc_wide, compare) {
  if (!inherits(compare, "acr_sowing")) .acr_abort("{.arg compare} must inherit from 'acr_sowing' in the current version.")
  if (nrow(zarc_wide) != 1L) {
    .acr_abort("ZARC comparison requires filters that resolve to exactly one official-schema row. Refine crop, UF, municipality, soil class, cycle group, management, or climate before comparing.")
  }
  cand <- compare$candidates
  req <- c("sowing_key", "is_feasible")
  .acr_required_cols(cand, req, "acr_sowing candidates")
  dec <- .acr_decendio_from_key(cand$sowing_key)
  risk <- as.character(unlist(zarc_wide[1, paste0("dec", dec), drop = FALSE], use.names = FALSE))
  risk[risk %in% c("", "NA", "NaN", "NULL")] <- NA_character_
  listed <- !is.na(risk)
  out <- tibble::tibble(
    .site_id = if (".site_id" %in% names(cand)) cand$.site_id else NA_character_,
    sowing_key = cand$sowing_key,
    decendio = dec,
    package_evaluable = if ("evaluable" %in% names(cand)) cand$evaluable else !is.na(cand$is_feasible),
    package_feasible = cand$is_feasible,
    zarc_risk_class_raw = risk,
    zarc_listed = listed
  )
  out$window_inclusion_agreement <- ifelse(
    out$package_evaluable %in% TRUE & !is.na(out$package_feasible),
    out$package_feasible == out$zarc_listed,
    NA
  )
  out
}

.acr_zarc_read <- function(source, path, season, cache) {
  if (source == "bundled") {
    fp <- system.file("extdata", "acr_demo_zarc.csv", package = "agriClimateRisk")
    if (!nzchar(fp)) .acr_abort("Bundled ZARC schema fixture was not found.")
    return(list(
      data = .acr_zarc_read_csv(fp),
      metadata = list(
        source_type = "bundled",
        official = FALSE,
        interpretation = "synthetic_schema_fixture_not_official_zarc_recommendation",
        license = "package fixture",
        path = fp
      )
    ))
  }
  if (source == "file") {
    if (is.null(path) || !is.character(path) || length(path) != 1L || !file.exists(path)) {
      .acr_abort("source='file' requires an existing local CSV path.")
    }
    return(list(
      data = .acr_zarc_read_csv(path),
      metadata = list(source_type = "file", official = NA, path = normalizePath(path, winslash = "/", mustWork = TRUE))
    ))
  }

  reg <- .acr_zarc_official_registry()
  if (is.null(season)) season <- "2026/2027"
  row <- reg[reg$season == season, , drop = FALSE]
  if (!nrow(row)) .acr_abort("No official ZARC resource is registered for season {.val {season}} in the current version. Use source='file' for another official CSV.")
  if (!is.null(path)) {
    url <- path
  } else {
    url <- row$url[1]
  }
  cache_dir <- tools::R_user_dir("agriClimateRisk", "cache")
  target <- file.path(cache_dir, paste0("zarc_", gsub("/", "_", season, fixed = TRUE), ".csv"))
  if (!isTRUE(cache) || !file.exists(target)) {
    dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
    tmp <- tempfile(fileext = ".csv")
    status <- tryCatch(utils::download.file(url, tmp, mode = "wb", quiet = TRUE), error = function(e) e)
    if (inherits(status, "error") || !file.exists(tmp) || file.info(tmp)$size <= 0) {
      .acr_abort("Official ZARC CSV could not be downloaded. Use source='file' with a locally downloaded official resource. The package never requires internet access for installation or bundled examples.")
    }
    if (isTRUE(cache)) {
      ok <- file.copy(tmp, target, overwrite = TRUE)
      if (!ok) .acr_abort("Official ZARC CSV was downloaded but could not be written to the cache.")
      unlink(tmp)
      fp <- target
    } else {
      fp <- tmp
    }
  } else {
    fp <- target
  }
  on.exit(if (!isTRUE(cache) && exists("fp") && file.exists(fp)) unlink(fp), add = TRUE)
  list(
    data = .acr_zarc_read_csv(fp),
    metadata = list(
      source_type = "official",
      official = TRUE,
      season = season,
      url = url,
      resource_id = row$resource_id[1],
      publisher = row$publisher[1],
      license = row$license[1],
      dataset = row$dataset[1],
      cached = isTRUE(cache),
      fetched_utc = .acr_now()
    )
  )
}

#' Import and compare ZARC planting-risk tables
#'
#' Imports a bundled schema fixture, a local CSV, or a registered official MAPA
#' ZARC resource. Package-derived planting windows are never relabelled as
#' official ZARC. When an `acr_sowing` result is compared, agreement refers only
#' to inclusion or exclusion of the planting decendio, not equivalence of
#' methodologies or risk probabilities.
#'
#' @param source `bundled`, `file`, or `official`.
#' @param path Local CSV path for `source='file'`, or an explicit official URL
#'   override for `source='official'`.
#' @param crop Crop name or official crop code filter.
#' @param uf Brazilian state abbreviation filter.
#' @param municipality Municipality name filter.
#' @param soil_class Official soil code or one of Arenoso, Textura Media,
#'   Argiloso, AD1 through AD6.
#' @param cycle_group Official cycle code or Grupo I through Grupo VI,
#'   Perene, or Semiperene.
#' @param season Season in `YYYY/YYYY` form.
#' @param compare Optional `acr_sowing` object.
#' @param cache Cache an optional official download in the R user cache.
#' @param ... Reserved for later ZARC schema extensions.
#' @return An S3 `acr_zarc` object.
#' @export
#' @seealso [climaterisk_sowing()], [climaterisk_report()]
#'   Extended executable examples are installed in
#'   `inst/examples/climaterisk_zarc.R`.
#' @references
#'
#'   Ministerio da Agricultura e Pecuaria (MAPA), Brazil.
#'   Zoneamento Agricola de Risco Climatico (ZARC), Tabua de Risco
#'   (open-data portal). The bundled fixture is synthetic and is not an
#'   official ZARC recommendation.
#' @examples
#'
#' z <- climaterisk_zarc(source = "bundled", crop = "MILHO_DEMO",
#'                       uf = "PB", municipality = "MUNICIPIO_DEMO",
#'                       soil_class = "AD4", cycle_group = "Grupo I",
#'                       season = "2026/2027")
#' summary(z)
climaterisk_zarc <- function(
  source = c("bundled", "file", "official"),
  path = NULL,
  crop = NULL,
  uf = NULL,
  municipality = NULL,
  soil_class = NULL,
  cycle_group = NULL,
  season = NULL,
  compare = NULL,
  cache = TRUE,
  ...
) {
  source <- .acr_match_arg(source, c("bundled", "file", "official"), "source")
  if (!is.logical(cache) || length(cache) != 1L || is.na(cache)) .acr_abort("{.arg cache} must be one non-missing logical value.")
  if (length(list(...))) .acr_abort("Additional ZARC parser options are reserved in the current version; {.arg ...} must be empty.")

  raw <- .acr_zarc_read(source, path, season, cache)
  z <- .acr_zarc_standardize(raw$data)
  z <- .acr_zarc_filter(z, crop = crop, uf = uf, municipality = municipality,
                        soil_class = soil_class, cycle_group = cycle_group, season = season)
  if (!nrow(z)) .acr_abort("The requested ZARC filters returned no rows.")

  long <- .acr_zarc_long(z)
  comparison <- tibble::tibble()
  agreement <- tibble::tibble()
  if (!is.null(compare)) {
    comparison <- .acr_zarc_compare_sowing(z, compare)
    valid <- comparison$package_evaluable %in% TRUE & !is.na(comparison$window_inclusion_agreement)
    agreement <- tibble::tibble(
      n_candidates = nrow(comparison),
      n_evaluable = sum(valid),
      n_agree = sum(comparison$window_inclusion_agreement %in% TRUE, na.rm = TRUE),
      agreement_fraction = if (sum(valid)) mean(comparison$window_inclusion_agreement[valid]) else NA_real_,
      interpretation = "planting-window inclusion agreement only; not methodological equivalence"
    )
  }

  filters <- list(crop = crop, uf = uf, municipality = municipality,
                  soil_class = soil_class, cycle_group = cycle_group, season = season)
  .acr_new_s3(
    "acr_zarc",
    zarc = tibble::as_tibble(z),
    long = long,
    filters = filters,
    source_metadata = raw$metadata,
    comparison = comparison,
    agreement = agreement,
    official_reproduction = FALSE,
    interpretation = "comparison_with_ZARC_not_ZARC_reproduction",
    provenance = .acr_provenance("climaterisk_zarc", .acr_hash(list(raw$metadata, filters, z)))
  )
}

#' @exportS3Method
print.acr_zarc <- function(x, ...) {
  .acr_compact_print(x, "acr_zarc", c(
    paste0("rows after filters: ", nrow(x$zarc)),
    paste0("planting-period rows: ", nrow(x$long)),
    paste0("source: ", x$source_metadata$source_type),
    "interpretation: comparison/import, not ZARC reproduction"
  ))
}

#' @exportS3Method
summary.acr_zarc <- function(object, ...) {
  x <- object$long
  tibble::tibble(
    n_records = nrow(object$zarc),
    n_decendio_rows = nrow(x),
    n_listed_periods = sum(x$zarc_listed, na.rm = TRUE),
    n_risk_20 = sum(x$risk_percent == 20, na.rm = TRUE),
    n_risk_30 = sum(x$risk_percent == 30, na.rm = TRUE),
    n_risk_40 = sum(x$risk_percent == 40, na.rm = TRUE),
    has_comparison = nrow(object$comparison) > 0
  )
}

#' @exportS3Method
as.data.frame.acr_zarc <- function(x, row.names = NULL, optional = FALSE, ...) {
  as.data.frame(x$long, row.names = row.names, optional = optional)
}
