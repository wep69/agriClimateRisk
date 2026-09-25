#' agriClimateRisk: stage-aware agroclimatic risk
#'
#' Version 1.0.0 consolidates standardized weather/QC, crop and hazard
#' specifications, thermal phenology, historical hazards and probabilities,
#' water balance, cycle completion, sowing decisions, cultivar comparisons,
#' multivariate disease-favorable and lodging-proxy events, compound hazards,
#' explicit bootstrap, Monte Carlo, and ensemble uncertainty workflows,
#' spatial risk layers, ZARC table import/comparison, and reference-versus-future climate scenarios with auditable ensemble metadata
#' and optional bias adjustment, crop-model output adapters, and probabilistic
#' seasonal-hindcast verification with fair finite-ensemble diagnostics, auditable workflow orchestration, validated caching, execution profiling, and reproducible reporting.
#'
#' Runtime validation is intentionally deferred to the final local validation
#' cycle. Development snapshots are not canonical R build tarballs.
#'
#' @importFrom stats aggregate approx ave setNames
#' @importFrom utils capture.output head tail
#' @keywords internal
"_PACKAGE"
