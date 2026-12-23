\name{climaterisk_stage}
\alias{climaterisk_stage}
\title{Derive thermal-time or imported crop-model phenology}
\usage{
climaterisk_stage(x, crop, sowing_date,
  method = c("auto", "thermal_time", "thermal_photoperiod", "external"),
  external = NULL, allow_incomplete = TRUE, return_daily = FALSE, ...)
}
\arguments{
\item{x}{An \code{acr_weather} object used as the temporal/site provenance anchor.}
\item{crop}{An \code{AcrCrop} specification defining the canonical crop-stage
vocabulary.}
\item{sowing_date}{One or more sowing dates. For external model output without a
sowing-date field, one date per external case is required.}
\item{method}{\code{thermal_time}, \code{external}, or \code{auto}. \code{auto} selects
external when \code{external} is supplied.}
\item{external}{For \code{method="external"}, a data frame/Python object or a list
containing \code{model}, \code{data} or \code{path}, optional \code{mapping}, and
\code{stage_map}. Model labels: canonical, rwofost, apsim, dssat, pcse, aquacrop.}
\item{allow_incomplete}{Retain crop-model cases that do not reach the declared
completion stage.}
\item{return_daily}{Return daily development/state variables as well as stage
intervals.}
\item{...}{Reserved.}
}
\value{An \code{acr_stage} object. External adapters set
\code{phenology_tier="C_crop_model"} and preserve model/source/mapping/hash metadata.}
\description{Derives stage windows from native thermal time or imports already-generated
crop-model phenology and selected state variables. The current version does not execute,
calibrate, or reproduce WOFOST, APSIM, DSSAT, PCSE, or AquaCrop. Numeric model
development indices require an explicit stage map; categorical stages may be mapped
explicitly or, when labels match the crop stage vocabulary, normalized directly.}
\details{Rwofost/PCSE DVS, APSIM report stages, DSSAT output fields, and AquaCrop
growth-stage values remain model semantics. Mapping them into \code{AcrCrop} stages is
an explicit analytical decision preserved in diagnostics. Native APSIM .db/.out reading
requires optional \code{apsimx}; native DSSAT output reading requires optional
\code{DSSAT}; Python objects require optional \code{reticulate}. Already-exported data
frames/CSV files use the native adapter and do not require those packages. Imported
state variables retain source-model numerical units; supply \code{external$units} to
preserve unit metadata. The current version does not silently convert state-variable
units.}
\references{
McMaster, G. S. and Wilhelm, W. W. (1997). Growing degree-days:
one equation, two interpretations. Agricultural and Forest
Meteorology, 87(4), 291-300.
}
\seealso{
\code{\link{climaterisk_crop}}, \code{\link{climaterisk_extremes}}

Extended executable examples are installed
in \file{inst/examples/climaterisk_stage.R}.
}
\examples{
w0 <- read.csv(system.file("extdata", "acr_demo_semiarid.csv",
                           package = "agriClimateRisk"))
w <- climaterisk_weather(
  w0, station = "station",
  variables = c(tmin = "tmin", tmax = "tmax", precip = "precip"),
  units = c(tmin = "degC", tmax = "degC", precip = "mm"))
crop <- climaterisk_crop(
  "maize", "demo",
  stages = data.frame(
    stage_id = c("emergence", "vegetative", "flowering",
                 "grain_fill", "maturity"),
    thermal_end = c(50, 150, 200, 250, 300)),
  thermal = list(tbase = 10, tupper = 30),
  metadata = list(max_cycle_days = 120),
  source = "synthetic teaching profile")
ph <- climaterisk_stage(w, crop, as.Date("2022-02-01"),
                        method = "thermal_time")
summary(ph)
}
