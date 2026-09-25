\name{climaterisk_map}
\alias{climaterisk_map}
\title{Create an auditable spatial agroclimatic-risk layer}
\details{Version 0.9.0 can match large vector-geometry keys in chunks without changing spatial values.}
\description{
Spatializes an already computed agroclimatic metric without silently
interpolating missing support. Version 0.7.0 supports vector or point layers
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
\item{method}{Spatialization method. Version 0.7.0 implements direct joins/points and regular native grids.}
\item{interpolation}{Must be \code{NULL} in version 0.7.0; interpolation is intentionally disabled pending separate validation.}
\item{mask}{Must be \code{NULL} in version 0.7.0.}
\item{crs}{Optional target or source coordinate reference system. Coordinate-only inputs default to EPSG:4326.}
\item{uncertainty}{Retain \code{lower} and \code{upper} columns or raster layers when available.}
\item{backend}{\code{auto}, \code{sf}, or \code{terra}.}
\item{...}{Optional \code{join_by} field for an \code{sf} attribute join.}
}
\value{
An S3 \code{acr_map} object containing the spatial layer, mapped metric,
backend, mapping method, coverage metadata, CRS, interpolation status and
provenance.
}
\seealso{\code{\link{climaterisk_probability}}, \code{\link{climaterisk_sowing}}}
