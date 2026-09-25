\name{climaterisk_capabilities}
\alias{climaterisk_capabilities}
\title{Inspect package capabilities and optional backends}
\usage{
climaterisk_capabilities(feature = NULL, installed_only = FALSE, refresh = FALSE)
}
\arguments{
  \item{feature}{Optional feature identifier filter.}
  \item{installed_only}{Whether to retain only capabilities whose required package is installed.}
  \item{refresh}{Reserved cache-refresh flag.}
}
\value{An S3 object of class \code{acr_capabilities}.}
\description{Inspect package capabilities and optional backends. The current implementation follows the audited scientific contracts described in the package specification.}
\examples{
# Three complete agronomic examples are installed under inst/examples and
# additional executable workflows are provided in the package vignettes.
}
