\name{climaterisk_compound}
\alias{climaterisk_compound}
\title{Evaluate compound agroclimatic hazards}
\description{Evaluate compound agroclimatic hazards}
\usage{
climaterisk_compound(
  x,
  relation = c("concurrent", "sequential", "conditional"),
  window = 0L,
  order = NULL,
  method = c("logical", "empirical", "run", "copula"),
  copula_family = "auto",
  stage = NULL,
  backend = "native",
  ...
)
}
\arguments{
\item{x}{List of at least two \code{acr_event} objects.}
\item{relation}{Concurrent, sequential, or conditional relation.}
\item{window}{Non-negative day tolerance/gap.}
\item{order}{Explicit hazard-ID order for sequential/conditional analysis.}
\item{method}{Native logical/empirical/run matching. Copula is not activated in 0.7.0.}
\item{copula_family}{Reserved copula-family label.}
\item{stage}{Optional stage-ID filter.}
\item{backend}{Native backend in 0.7.0.}
\item{...}{Reserved options.}}
\value{An S3 object of class \code{acr_compound} with matched events, valid compound cases, empirical joint summary, marginal/dependence diagnostics, and provenance.}
