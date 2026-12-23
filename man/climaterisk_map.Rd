\name{climaterisk_map}
\alias{climaterisk_map}
\title{Create an auditable spatial agroclimatic-risk layer}
\details{The current version can match large vector-geometry keys in chunks without
changing
spatial values.}
\description{
Spatializes an already computed agroclimatic metric without silently
interpolating missing support. The current version supports vector or point layers
through \pkg{sf} and regular native grids through \pkg{terra}.
}
\usage{
climaterisk_map(
  x,
  metric,
  geometry = NULL,
  method = c("native_grid", "join", "interpolate"),
  interpolation = NULL,
  mask = NULL,
  crs = NULL,
  uncertainty = TRUE,
  backend = c("auto", "terra", "sf"),
  ...
)
}
\arguments{
\item{x}{A supported agriClimateRisk result object or data frame.}
\item{metric}{Numeric or logical metric column to map.}
\item{geometry}{Optional \code{sf} geometry.}
\item{method}{Spatialization method. The current version implements direct joins/points
and
regular native grids.}
\item{interpolation}{Must be \code{NULL} in the current version; interpolation is
intentionally disabled pending separate validation.}
\item{mask}{Must be \code{NULL} in the current version.}
\item{crs}{Optional target or source coordinate reference system. Coordinate-only inputs
default to EPSG:4326.}
\item{uncertainty}{Retain \code{lower} and \code{upper} columns or raster layers when
available.}
\item{backend}{\code{auto}, \code{sf}, or \code{terra}.}
\item{...}{Optional \code{join_by} field for an \code{sf} attribute join.}
}
\value{
An S3 \code{acr_map} object containing the spatial layer, mapped metric,
backend, mapping method, coverage metadata, CRS, interpolation status and
provenance.
}
\seealso{\code{\link{climaterisk_probability}}, \code{\link{climaterisk_sowing}}}
\references{
IPCC (2021). Climate Change 2021: The Physical Science Basis.
Annex VI: Climatic impact-driver and extreme indices. Cambridge
University Press.
}
\examples{
# Extended examples: inst/examples/climaterisk_map.R
d <- read.csv(system.file("extdata",
                          "acr_demo_spatial_risk.csv",
                          package = "agriClimateRisk"))
# sf/terra are optional Suggests; the call is guarded so the
# example also runs without them (declared, not silent).
if (requireNamespace("sf", quietly = TRUE)) {
  m <- climaterisk_map(d, "heat_risk", backend = "sf",
                       method = "native_grid")
  summary(m)
} else {
  message("sf not installed; map example skipped (declared).")
}
}
