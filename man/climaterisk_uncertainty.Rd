\name{climaterisk_uncertainty}
\alias{climaterisk_uncertainty}
\title{Propagate uncertainty in agroclimatic risk results}
\description{Propagate uncertainty in agroclimatic risk results}
\usage{
climaterisk_uncertainty(
  object,
  sources = c("years"),
  method = c("bootstrap", "monte_carlo", "ensemble", "decompose"),
  R = 1000L,
  block_length = NULL,
  distributions = NULL,
  conf = 0.95,
  seed = 20260831L,
  parallel = FALSE,
  ...
)
}
\arguments{
\item{object}{Supported result object, or a compatible result list for ensemble spread.}
\item{sources}{Labels for uncertainty sources.}
\item{method}{Bootstrap, Monte Carlo, ensemble, or source-wise scenario variance decomposition.}
\item{R}{Number of bootstrap or Monte Carlo draws.}
\item{block_length}{Optional block metadata; whole exposure/year is the default resampling unit.}
\item{distributions}{Named Monte Carlo distribution specifications.}
\item{conf}{Interval level.}
\item{seed}{Recorded reproducibility seed.}
\item{parallel}{Must be FALSE in 0.7.0 pending cross-platform validation.}
\item{...}{Monte Carlo \code{recompute} function or ensemble \code{metric}.}}
\value{An S3 \code{acr_uncertainty} object. For scenario decomposition, the summary contains exact between/within sum-of-squares partitions for each requested source; fractions from different sources are not additive.}
