\name{climaterisk_hazard}
\alias{climaterisk_hazard}
\title{Define a validated agroclimatic hazard}
\description{Define a validated agroclimatic hazard}
\usage{
climaterisk_hazard(
  name, type, variable = NULL, threshold = NULL, direction = NULL,
  duration = NULL, aggregation = NULL, parameters = list(),
  vulnerability = list(), reference = NA_character_, metadata = list(),
  hazard_id = NULL, validate = TRUE
)
}
\arguments{
\item{name}{Human-readable hazard name.}
\item{type}{Hazard family, including disease_favorable and lodging_proxy in 0.7.0.}
\item{variable}{Primary standardized variable for scalar hazards.}
\item{threshold}{Scalar hazard threshold.}
\item{direction}{Threshold direction.}
\item{duration}{Minimum consecutive duration.}
\item{aggregation}{Severity aggregation.}
\item{parameters}{Additional settings. Multivariate hazards require explicit clauses.}
\item{vulnerability}{Optional stage-vulnerability metadata.}
\item{reference}{Scientific or user-rule provenance.}
\item{metadata}{Additional metadata.}
\item{hazard_id}{Stable identifier.}
\item{validate}{Run S7 validation.}}
\value{An S7 \code{AcrHazard} object.}
