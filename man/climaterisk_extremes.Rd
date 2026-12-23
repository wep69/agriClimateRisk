\name{climaterisk_extremes}
\alias{climaterisk_extremes}
\title{Detect agroclimatic extreme, stress, and multivariate favorable events}
\description{Detect threshold/run events and, with \code{method="eva"}, fit a
native per-site GEV to complete annual blocks and report return levels with
profile-likelihood intervals (measured coverage 0.89-0.92 at nominal 95\%
for n=20-50 blocks in the Fase 1 simulation). Exposures containing missing
hazard-variable days,
or partial calendar years without stages, are invalid for probability
denominators under every \code{na_policy}: missing days are never recoded as
event-free.}
\usage{
climaterisk_extremes(
  x, hazard, crop = NULL, stages = NULL,
  method = c("threshold", "runs", "eva"), eva = list(),
  backend = c("native", "extRemes"),
  na_policy = c("propagate", "break_run", "omit"),
  exposure_window = c("calendar_year", "observed"), ...
)
}
\arguments{
\item{x}{\code{acr_weather} or \code{acr_balance}.}
\item{hazard}{An \code{AcrHazard}.}
\item{crop}{Optional \code{AcrCrop}.}
\item{stages}{Optional \code{acr_stage}.}
\item{method}{Threshold/run detection or EVA.}
\item{eva}{EVA settings: \code{type} (only \code{"GEV"}),
\code{return_periods}, \code{conf}, \code{min_blocks} (default 20, minimum
10), \code{min_completeness} (default 0.95). Unknown settings error.}
\item{backend}{\code{"native"}; \code{"extRemes"} errors and directs to the
native per-site GEV (the former pooled adapter was removed).}
\item{na_policy}{Missing-data rule for run detection; denominator validity
does not depend on it.}
\item{exposure_window}{Without stages, \code{"calendar_year"} (default)
requires the full year; \code{"observed"} explicitly declares a short-window
estimand with a warning and status.}
\item{...}{Must be empty.}}
\value{An S3 \code{acr_event} object with events, exposure table (including
\code{n_missing}, \code{completeness}, \code{exposure_status}), daily flags,
hazard definition, and for EVA \code{return_levels} and per-site
\code{eva_model}, diagnostics and provenance.}
\references{
Coles, S. (2001). An Introduction to Statistical Modeling
of Extreme Values. Springer.

IPCC (2021). Climate Change 2021: The Physical Science Basis.
Annex VI: Climatic impact-driver and extreme indices. Cambridge
University Press.
}
\seealso{
\code{\link{climaterisk_hazard}}, \code{\link{climaterisk_probability}},
\code{\link{climaterisk_extremes_trend}}, \code{\link{climaterisk_pot}}

Extended executable examples are installed
in \file{inst/examples/climaterisk_extremes.R}.
}
\examples{
w0 <- read.csv(system.file("extdata", "acr_demo_semiarid.csv",
                           package = "agriClimateRisk"))
w <- climaterisk_weather(
  w0, station = "station",
  variables = c(tmin = "tmin", tmax = "tmax", precip = "precip"),
  units = c(tmin = "degC", tmax = "degC", precip = "mm"))
ev <- climaterisk_extremes(
  w, climaterisk_hazard("heat", "heat", threshold = 36,
                        duration = 3))
head(ev$events)
ev$exposure
}
