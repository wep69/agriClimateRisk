.acr_capability_registry <- function() {
  tibble::tribble(
    ~feature, ~engine, ~package, ~min_version, ~status, ~introduced, ~validation_tier,
    "weather_tabular", "native", NA_character_, NA_character_, "implemented", "0.1.0", "analytical",
    "weather_sf", "sf", "sf", NA_character_, "optional", "0.5.0", "pending_local_validation",
    "weather_raster", "terra", "terra", NA_character_, "optional", "0.5.0", "pending_local_validation",
    "qc", "native", NA_character_, NA_character_, "implemented", "0.1.0", "analytical",
    "gdd", "native", NA_character_, NA_character_, "implemented", "0.1.0", "analytical",
    "basic_indices", "native", NA_character_, NA_character_, "implemented", "0.1.0", "analytical",
    "thermal_phenology", "native", NA_character_, NA_character_, "implemented", "0.1.0", "known_truth",
    "hazard_spec", "S7", "S7", "0.2.2", "implemented", "0.2.0", "contract",
    "water_balance", "native", NA_character_, NA_character_, "implemented", "0.2.0", "analytical",
    "heat_events", "native", NA_character_, NA_character_, "implemented", "0.2.0", "known_truth",
    "frost_events", "native", NA_character_, NA_character_, "implemented", "0.2.0", "known_truth",
    "dry_spell", "native", NA_character_, NA_character_, "implemented", "0.2.0", "known_truth",
    "water_stress_events", "native", NA_character_, NA_character_, "implemented", "0.2.0", "analytical",
    "harvest_rain", "native", NA_character_, NA_character_, "implemented", "0.2.0", "known_truth",
    "historical_probability", "native", NA_character_, NA_character_, "implemented", "0.2.0", "analytical",
    "cycle_completion", "native", NA_character_, NA_character_, "implemented", "0.3.0", "known_truth",
    "sowing_windows", "native", NA_character_, NA_character_, "implemented", "0.3.0", "known_truth",
    "pareto_decision", "native", NA_character_, NA_character_, "implemented", "0.3.0", "known_truth",
    "cultivar_comparison", "native", NA_character_, NA_character_, "implemented", "0.3.0", "known_truth",
    "disease_favorable_weather", "native", NA_character_, NA_character_, "implemented", "0.4.0", "known_truth",
    "lodging_weather_proxy", "native", NA_character_, NA_character_, "implemented", "0.4.0", "known_truth",
    "compound_concurrent", "native", NA_character_, NA_character_, "implemented", "0.4.0", "known_truth",
    "compound_sequential", "native", NA_character_, NA_character_, "implemented", "0.4.0", "known_truth",
    "uncertainty_bootstrap", "native", NA_character_, NA_character_, "implemented", "0.4.0", "analytical",
    "uncertainty_monte_carlo", "native", NA_character_, NA_character_, "implemented", "0.4.0", "known_truth",
    "uncertainty_ensemble", "native", NA_character_, NA_character_, "implemented", "0.4.0", "analytical",
    "spatial_sf", "sf", "sf", NA_character_, "implemented", "0.5.0", "pending_local_validation",
    "spatial_native_grid", "terra", "terra", NA_character_, "implemented", "0.5.0", "pending_local_validation",
    "zarc_bundled_file", "native", NA_character_, NA_character_, "implemented", "0.5.0", "known_truth",
    "zarc_official_download", "utils", NA_character_, NA_character_, "implemented", "0.5.0", "pending_local_validation",
    "zarc_sowing_comparison", "native", NA_character_, NA_character_, "implemented", "0.5.0", "known_truth",
    "scenario_analysis", "native", NA_character_, NA_character_, "implemented", "0.6.0", "known_truth",
    "scenario_sowing_shift", "native", NA_character_, NA_character_, "implemented", "0.6.0", "known_truth",
    "scenario_ensemble_agreement", "native", NA_character_, NA_character_, "implemented", "0.6.0", "analytical",
    "scenario_variance_decompose", "native", NA_character_, NA_character_, "implemented", "0.6.0", "analytical",
    "bias_qmap", "qmap", "qmap", "1.0-6", "optional", "0.6.0", "pending_local_validation",
    "bias_xsdba", "xsdba", "reticulate", NA_character_, "optional", "0.6.0", "pending_local_validation",
    "cropmodel_external_table", "native", NA_character_, NA_character_, "implemented", "0.7.0", "known_truth",
    "cropmodel_rwofost", "Rwofost", "Rwofost", "0.8-7", "optional", "0.7.0", "pending_local_validation",
    "cropmodel_apsim", "apsimx", "apsimx", "2.8.271", "optional", "0.7.0", "pending_local_validation",
    "cropmodel_dssat", "DSSAT", "DSSAT", "0.0.9", "optional", "0.7.0", "pending_local_validation",
    "cropmodel_pcse", "pcse", "reticulate", NA_character_, "optional", "0.7.0", "pending_local_validation",
    "cropmodel_aquacrop", "aquacrop", "reticulate", NA_character_, "optional", "0.7.0", "pending_local_validation",
    "forecast_hindcast", "native", NA_character_, NA_character_, "implemented", "0.8.0", "known_truth",
    "forecast_brier", "native", NA_character_, NA_character_, "implemented", "0.8.0", "analytical",
    "forecast_fair_brier", "native", NA_character_, NA_character_, "implemented", "0.8.0", "analytical",
    "forecast_reliability", "native", NA_character_, NA_character_, "implemented", "0.8.0", "known_truth",
    "forecast_roc_auc", "native", NA_character_, NA_character_, "implemented", "0.8.0", "analytical",
    "forecast_cost_loss", "native", NA_character_, NA_character_, "implemented", "0.8.0", "known_truth",
    "forecast_verification_golden", "verification", "verification", "1.45", "optional", "0.8.0", "pending_local_validation",
    "forecast_xskillscore_golden", "xskillscore", "reticulate", NA_character_, "optional", "0.8.0", "pending_local_validation",
    "workflow_orchestration", "native", NA_character_, NA_character_, "implemented", "0.9.0", "known_truth",
    "workflow_cache", "native", NA_character_, NA_character_, "implemented", "0.9.0", "known_truth",
    "workflow_profiling", "native", NA_character_, NA_character_, "implemented", "0.9.0", "analytical",
    "plot_base_graphics", "native", NA_character_, NA_character_, "implemented", "1.1.0.9001", "known_truth",
    "interpretation_table", "native", NA_character_, NA_character_, "implemented", "1.1.0.9001", "known_truth",
    "report_markdown", "native", NA_character_, NA_character_, "implemented", "0.9.0", "known_truth",
    "report_rmarkdown", "rmarkdown", "rmarkdown", NA_character_, "optional", "0.9.0", "pending_local_validation",
    "report_quarto", "quarto_cli", NA_character_, NA_character_, "optional", "0.9.0", "pending_local_validation",
    "spatial_chunked_join", "native", NA_character_, NA_character_, "implemented", "0.9.0", "known_truth",
    "chilling", "chillR", "chillR", NA_character_, "planned", "future", "pending",
    "drought_indices", "SPEI", "SPEI", NA_character_, "planned", "future", "pending",
    "bayes_beta_binomial_pooling", "native", NA_character_, NA_character_, "implemented", "1.2.0.9001", "known_truth",
    "bayes_brms_hierarchical_logistic", "brms", "brms", NA_character_, "optional", "1.2.0.9001", "pending_local_validation",
    "gev_nonstationary_trend_per", "native", NA_character_, NA_character_, "implemented", "1.2.0.9001", "known_truth",
    "pot_gpd_declustering", "native", NA_character_, NA_character_, "implemented", "1.2.0.9001", "known_truth",
    "compound_copula_dependence", "native", NA_character_, NA_character_, "implemented", "1.2.0.9001", "known_truth",
    "conformal_by_stage", "native", NA_character_, NA_character_, "implemented", "1.2.0.9001", "known_truth",
    "hawkins_sutton_partition", "native", NA_character_, NA_character_, "implemented", "1.2.0.9001", "known_truth",
    "storylines_conditional", "native", NA_character_, NA_character_, "implemented", "1.2.0.9001", "known_truth",
    "bias_qdm_cdft_native", "native", NA_character_, NA_character_, "implemented", "1.2.0.9001", "known_truth",
    "extreme_value_analysis", "native_gev_profile", NA_character_, NA_character_, "implemented", "1.0.0.9001", "known_truth"
  )
}

#' Inspect agriClimateRisk capabilities and optional backends
#'
#' @param feature Optional feature filter.
#' @param installed_only Keep only rows whose required packages are installed.
#' @param refresh Reserved for future cache refresh behavior.
#' @return An `acr_capabilities` object.
#' @export
#' @seealso [climaterisk_doctor()], [agriClimateRisk-package()]
#'   Extended executable examples are installed in
#'   `inst/examples/climaterisk_capabilities.R`.
#' @references
#'
#'   Pereira, W. E. and Pereira Martinez, M. H. (2026).
#'   agriClimateRisk: Stage-Aware Agroclimatic Risk Analysis for Crops.
#'   R package version 1.2.0 (see DESCRIPTION and NEWS).
#' @examples
#'
#' cap <- climaterisk_capabilities()
#' head(cap$capabilities)
#' climaterisk_capabilities("gdd")
climaterisk_capabilities <- function(feature = NULL, installed_only = FALSE, refresh = FALSE) {
  reg <- .acr_capability_registry()
  reg$installed <- vapply(reg$package, function(p) is.na(p) || requireNamespace(p, quietly = TRUE), logical(1))
  reg$version <- vapply(reg$package, function(p) if (is.na(p) || !requireNamespace(p, quietly = TRUE)) NA_character_ else as.character(utils::packageVersion(p)), character(1))
  if (!is.null(feature)) reg <- reg[reg$feature %in% feature, , drop = FALSE]
  if (isTRUE(installed_only)) reg <- reg[reg$installed, , drop = FALSE]
  .acr_new_s3("acr_capabilities", capabilities=tibble::as_tibble(reg),refresh=isTRUE(refresh),provenance=.acr_provenance("climaterisk_capabilities"))
}

#' @exportS3Method
print.acr_capabilities <- function(x, ...) {
  z <- x$capabilities
  .acr_compact_print(x,"acr_capabilities",c(paste0("features: ",nrow(z)),paste0("implemented: ",sum(z$status=="implemented")),paste0("optional engines installed: ",sum(z$installed & !is.na(z$package)))))
  print(z,n=nrow(z)); invisible(x)
}
