\name{climaterisk_extremes}
\alias{climaterisk_extremes}
\title{Detect agroclimatic extreme, stress, and multivariate favorable events}
\description{Detect agroclimatic extreme, stress, and multivariate favorable events}
\usage{
climaterisk_extremes(
  x, hazard, crop = NULL, stages = NULL,
  method = c("threshold", "runs", "eva"), eva = list(),
  backend = c("native", "extRemes"),
  na_policy = c("propagate", "break_run", "omit"), ...
)
}
\arguments{
\item{x}{\code{acr_weather} or \code{acr_balance}.}
\item{hazard}{An \code{AcrHazard}.}
\item{crop}{Optional \code{AcrCrop}.}
\item{stages}{Optional \code{acr_stage}.}
\item{method}{Threshold/run detection or scalar EVA.}
\item{eva}{Optional EVA settings.}
\item{backend}{Native or extRemes for scalar EVA.}
\item{na_policy}{Missing-data rule.}
\item{...}{Reserved backend options.}}
\value{An S3 \code{acr_event} object with events, exposure table, daily flags, hazard definition, diagnostics and provenance.}
