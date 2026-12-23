\name{climaterisk_capabilities}
\alias{climaterisk_capabilities}
\title{Inspect package capabilities and optional backends}
\usage{
climaterisk_capabilities(feature = NULL, installed_only = FALSE, refresh = FALSE)
}
\arguments{
  \item{feature}{Optional feature identifier filter.}
  \item{installed_only}{Whether to retain only capabilities whose required package is
  installed.}
  \item{refresh}{Reserved cache-refresh flag.}
}
\value{An S3 object of class \code{acr_capabilities}.}
\description{Inspect package capabilities and optional backends. The current
implementation follows the audited scientific contracts described in the package
specification.}
\references{
Pereira, W. E. and Pereira Martinez, M. H. (2026).
agriClimateRisk: Stage-Aware Agroclimatic Risk Analysis for Crops.
R package version 1.2.0 (see DESCRIPTION and NEWS).
}
\seealso{
\code{\link{climaterisk_doctor}}, \code{\link{agriClimateRisk-package}}

Extended executable examples are installed
in \file{inst/examples/climaterisk_capabilities.R}.
}
\examples{
cap <- climaterisk_capabilities()
head(cap$capabilities)
climaterisk_capabilities("gdd")
}
