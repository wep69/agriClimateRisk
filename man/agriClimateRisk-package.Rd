\name{agriClimateRisk-package}
\alias{agriClimateRisk-package}
\alias{agriClimateRisk}
\title{agriClimateRisk: Stage-Aware Agroclimatic Risk Analysis for Crops}
\description{Stage-aware agroclimatic risk analysis conditioned on crop,
cultivar, phenological stage, sowing decision and climate scenario:
standardized weather and quality control, validated crop, hazard and
plan specifications, thermal indices and phenology, root-zone water
balance, stage-aware single and compound hazards, historical
probabilities with calibrated intervals, crop-cycle completion,
sowing-window evaluation, cultivar/result comparison, uncertainty
propagation, interpretation tables and plots that always draw the
stored uncertainty labelled by kind, spatial risk layers, ZARC table
import/comparison, audited historical-versus-future climate-scenario
analysis, adapters for importing crop-model phenology/state output
without executing the external crop models, hindcast-based
probabilistic verification, auditable workflow orchestration,
validated caching, reproducible reporting without scientific
recomputation, and a Bayesian/new-techniques layer (beta-binomial
partial pooling, non-stationary GEV, peaks over threshold, copula
dependence, conformal calibration, ensemble partition and
storylines, guard-railed bias adjustment). Version 1.2.0 is the
final version closed on 2026-12-23; publication is pending its
own approval gate: not published, tagged or submitted to CRAN
yet. See NEWS and \file{inst/REFERENCE_NOTES.md} for status,
calibration evidence and positioning against comparable packages.}
\docType{package}
\references{
Pereira, W. E. and Pereira Martinez, M. H. (2026).
agriClimateRisk: Stage-Aware Agroclimatic Risk Analysis for Crops.
R package version 1.2.0 (see DESCRIPTION and NEWS).

IPCC (2021). Climate Change 2021: The Physical Science Basis.
Annex VI: Climatic impact-driver and extreme indices. Cambridge
University Press.
}
\seealso{
\code{\link{climaterisk_capabilities}}, \code{\link{climaterisk_doctor}},
\code{\link{climaterisk_workflow}}
}
\examples{
cap <- climaterisk_capabilities()
head(cap$capabilities)
}
