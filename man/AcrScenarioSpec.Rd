\name{AcrScenarioSpec}
\alias{AcrScenarioSpec}
\title{Formal climate-scenario specification class}
\description{
S7 class storing baseline/future periods, GCM/member/SSP metadata, calendar,
bias-adjustment policy, training period and provenance for a climate-scenario
analysis. Prefer the validated object created inside \code{climaterisk_scenario()}.
}
\usage{
AcrScenarioSpec(
  scenario_id,
  baseline_period,
  future_period,
  gcm,
  member,
  ssp,
  calendar,
  bias_adjustment,
  training_period,
  spatial_resolution,
  provenance
)
}
\arguments{
\item{scenario_id}{Single non-empty scenario identifier.}
\item{baseline_period}{Two ISO date strings.}
\item{future_period}{Two ISO date strings.}
\item{gcm}{GCM identifiers, one per member.}
\item{member}{Member identifiers, equal length to gcm/ssp.}
\item{ssp}{SSP identifiers, equal length to gcm/member.}
\item{calendar}{gregorian, noleap, 365_day or 360_day; never converted
silently.}
\item{bias_adjustment}{none, qmap or xsdba.}
\item{training_period}{Empty or two ISO date strings ending before the
future period.}
\item{spatial_resolution}{Declared spatial resolution.}
\item{provenance}{List of provenance metadata.}
}
\references{
Vaughan, D. et al. S7: an object oriented system
successor to S3 and S4. R package. Specification objects only;
result objects remain S3 for interoperability.

Hawkins, E. and Sutton, R. (2009). The potential to narrow
uncertainty in regional climate predictions. Bulletin of the
American Meteorological Society, 90(8), 1095-1107.
}
\seealso{
\code{\link{climaterisk_scenario}}, \code{\link{climaterisk_uncertainty}}
}
\examples{
# Constructed and validated by climaterisk_scenario(); see its
# example and inst/examples/climaterisk_scenario.R. The class
# itself is the stored contract:
AcrScenarioSpec
}
