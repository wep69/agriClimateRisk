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
\item{future}{One \code{acr_weather} model member or a named list of members. Each member may contain model-historical and future periods.}
\item{crop}{An \code{AcrCrop} definition.}
\item{hazards}{A non-empty list of \code{AcrHazard} definitions.}
\item{baseline_period}{Two ordered dates defining the reference analysis period.}
\item{future_period}{Two ordered dates defining the future analysis period.}
\item{bias_adjustment}{One of \code{none}, \code{qmap}, or \code{xsdba}. Bias adjustment is never selected automatically as a scientific necessity.}
\item{training_period}{Two ordered dates used only for bias-adjustment training. Required for qmap/xsdba and must end before the future period.}
\item{comparison}{Primary comparison representation: future absolute value, future-minus-baseline delta, or future/baseline ratio. All raw values and deltas are retained.}
\item{scenario_metadata}{Named list. A \code{members} data frame may contain \code{label}, \code{gcm}, \code{member}, and \code{ssp}; optional fields configure bias adjustment and provenance.}
\item{backend}{\code{auto}, \code{native}, \code{qmap}, or \code{xsdba}.}
\item{...}{Supply \code{sowing_date} for fixed-date hazard risk or \code{sowing_dates} for sowing-window mode. The latter may also receive constraints, objectives, completion_min, pareto, weights, deadline, fatal_hazards, soil, and balance_args.}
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
