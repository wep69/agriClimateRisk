#' agriClimateRisk: stage-aware agroclimatic risk
#'
#' Stage-aware agroclimatic risk analysis conditioned on crop, cultivar,
#' phenological stage, sowing decision and climate scenario: weather/QC,
#' crop and hazard specifications, thermal phenology, water balance,
#' stage-aware single and compound hazards, calibrated historical
#' probabilities, cycle completion, sowing decisions, cultivar
#' comparisons, uncertainty propagation, interpretation tables/plots,
#' spatial layers, ZARC import/comparison, scenario analysis with
#' ensemble metadata and guard-railed bias adjustment, crop-model
#' output adapters, hindcast verification, auditable workflows,
#' validated caching, reproducible reporting, and a Bayesian layer
#' (beta-binomial pooling, non-stationary GEV, POT, copulas, conformal,
#' partition/storylines).
#'
#' Version 1.2.0 is the final version closed on 2026-12-23;
#' publication is pending its own approval gate: not published,
#' tagged or submitted to CRAN yet. See NEWS and
#' `inst/REFERENCE_NOTES.md` for status, measured
#' calibration and positioning against comparable packages.
#'
#' @seealso [climaterisk_capabilities()], [climaterisk_doctor()],
#'   [climaterisk_workflow()]
#' @references Pereira, W. E. and Pereira Martinez, M. H. (2026).
#'   agriClimateRisk: Stage-Aware Agroclimatic Risk Analysis for Crops.
#'   R package version 1.2.0 (see DESCRIPTION and NEWS).
#' @examples
#' cap <- climaterisk_capabilities()
#' head(cap$capabilities)
#'
#' @importFrom graphics abline axis axis.Date axTicks legend lines mtext par plot points polygon rect segments text
#' @importFrom grDevices adjustcolor
#' @importFrom stats aggregate approx ave setNames
#' @importFrom utils capture.output head tail
#' @keywords internal
"_PACKAGE"
