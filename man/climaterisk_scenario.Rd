\name{climaterisk_scenario}
\alias{climaterisk_scenario}
\title{Compare agroclimatic risk under reference and future climate scenarios}
\description{
Applies identical crop and hazard definitions to a reference climate and one
or more future climate-model members. Optional bias adjustment is trained only
on the declared historical training period. Calendars are never converted
silently.
}
\usage{
climaterisk_scenario(
  reference,
  future,
  crop,
  hazards,
  baseline_period,
  future_period,
  bias_adjustment = c("none", "qmap", "xsdba"),
  training_period = NULL,
  comparison = c("absolute", "delta", "ratio"),
  scenario_metadata = list(),
  backend = "auto",
  ...
)
}
\arguments{
\item{reference}{Historical/reference \code{acr_weather} observations.}
\item{future}{One \code{acr_weather} model member or a named list of members. Each
member may contain model-historical and future periods.}
\item{crop}{An \code{AcrCrop} definition.}
\item{hazards}{A non-empty list of \code{AcrHazard} definitions.}
\item{baseline_period}{Two ordered dates defining the reference analysis period.}
\item{future_period}{Two ordered dates defining the future analysis period.}
\item{bias_adjustment}{One of \code{none}, \code{qmap}, or \code{xsdba}. Bias adjustment
is never selected automatically as a scientific necessity.}
\item{training_period}{Two ordered dates used only for bias-adjustment training.
Required for qmap/xsdba and must end before the future period.}
\item{comparison}{Primary comparison representation: future absolute value,
future-minus-baseline delta, or future/baseline ratio. All raw values and deltas are
retained.}
\item{scenario_metadata}{Named list. A \code{members} data frame may contain
\code{label}, \code{gcm}, \code{member}, and \code{ssp}; optional fields configure bias
adjustment and provenance.}
\item{backend}{\code{auto}, \code{native}, \code{qmap}, or \code{xsdba}.}
\item{...}{Supply \code{sowing_date} for fixed-date hazard risk or \code{sowing_dates}
for sowing-window mode. The latter may also receive constraints, objectives,
completion_min, pareto, weights, deadline, fatal_hazards, soil, and balance_args.}
}
\value{
An S3 \code{acr_scenario} object containing an \code{AcrScenarioSpec}, baseline
and member results, long-format future metrics, matched changes, ensemble
agreement, optional sowing-window shifts, bias-adjustment diagnostics,
adjusted member weather objects, uncertainty metadata and provenance.
}
\details{
The default is no bias adjustment. The qmap backend performs empirical quantile
mapping and is explicitly marked non-trend-preserving. The xsdba backend uses
Quantile Delta Mapping by default and remains optional through reticulate.
Independent corrections are rejected if they create physically inconsistent
Tmin/Tmax or impossible bounded variables. A 360_day calendar is never
converted silently to Gregorian dates.
}
\references{
Hawkins, E. and Sutton, R. (2009). The potential to narrow
uncertainty in regional climate predictions. Bulletin of the
American Meteorological Society, 90(8), 1095-1107.

Cannon, A. J., Sobie, S. R. and Murdock, T. Q. (2015). Bias
correction of GCM precipitation by quantile mapping: how well do
methods preserve changes in quantiles and extremes? Journal of
Climate, 28(17), 6938-6959.
}
\seealso{
\code{\link{AcrScenarioSpec}}, \code{\link{climaterisk_uncertainty}},
\code{\link{climaterisk_partition}}, \code{\link{climaterisk_bias_adjust}}

Extended executable examples are installed
in \file{inst/examples/climaterisk_scenario.R}.
}
\examples{
d <- read.csv(system.file("extdata", "acr_demo_cmip.csv",
                          package = "agriClimateRisk"))
mk <- function(x) climaterisk_weather(
  x, station = "station", lon = "lon", lat = "lat",
  variables = c(tmin = "tmin", tmax = "tmax",
                precip = "precip"),
  units = c(tmin = "degC", tmax = "degC", precip = "mm"))
ref <- mk(d[d$role == "reference", ])
labs <- unique(d$label[d$role != "reference"])
fut <- lapply(labs, function(l) mk(d[d$label == l, ]))
names(fut) <- labs
md <- unique(d[d$role != "reference",
               c("label", "gcm", "member", "ssp")])
crop <- climaterisk_crop(
  "maize", "demo",
  stages = data.frame(
    stage_id = c("emergence", "flowering", "maturity"),
    thermal_end = c(50, 180, 300)),
  thermal = list(tbase = 10, tupper = 40),
  source = "synthetic teaching")
h <- climaterisk_hazard("flowering heat", "heat",
                        hazard_id = "heat30", threshold = 30,
                        duration = 2,
                        vulnerability = list(flowering = 1))
sc <- climaterisk_scenario(
  ref, fut, crop, list(h),
  baseline_period = c("1991-01-01", "1995-12-31"),
  future_period = c("2041-01-01", "2045-12-31"),
  scenario_metadata = list(scenario_id = "demo", members = md),
  sowing_date = "02-01")
sc$ensemble_agreement
}
