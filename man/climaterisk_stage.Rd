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
\item{crop}{An \code{AcrCrop} specification defining the canonical crop-stage vocabulary.}
\item{sowing_date}{One or more sowing dates. For external model output without a sowing-date field, one date per external case is required.}
\item{method}{\code{thermal_time}, \code{external}, or \code{auto}. \code{auto} selects external when \code{external} is supplied.}
\item{external}{For \code{method="external"}, a data frame/Python object or a list containing \code{model}, \code{data} or \code{path}, optional \code{mapping}, and \code{stage_map}. Model labels: canonical, rwofost, apsim, dssat, pcse, aquacrop.}
\item{allow_incomplete}{Retain crop-model cases that do not reach the declared completion stage.}
\item{return_daily}{Return daily development/state variables as well as stage intervals.}
\item{...}{Reserved.}
}
\value{An \code{acr_stage} object. External adapters set \code{phenology_tier="C_crop_model"} and preserve model/source/mapping/hash metadata.}
\description{Derives stage windows from native thermal time or imports already-generated crop-model phenology and selected state variables. Version 0.7.0 does not execute, calibrate, or reproduce WOFOST, APSIM, DSSAT, PCSE, or AquaCrop. Numeric model development indices require an explicit stage map; categorical stages may be mapped explicitly or, when labels match the crop stage vocabulary, normalized directly.}
\details{Rwofost/PCSE DVS, APSIM report stages, DSSAT output fields, and AquaCrop growth-stage values remain model semantics. Mapping them into \code{AcrCrop} stages is an explicit analytical decision preserved in diagnostics. Native APSIM .db/.out reading requires optional \code{apsimx}; native DSSAT output reading requires optional \code{DSSAT}; Python objects require optional \code{reticulate}. Already-exported data frames/CSV files use the native adapter and do not require those packages. Imported state variables retain source-model numerical units; supply \code{external$units} to preserve unit metadata. Version 0.7.0 does not silently convert state-variable units.}
