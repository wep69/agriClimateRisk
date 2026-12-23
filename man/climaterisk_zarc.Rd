\name{climaterisk_zarc}
\alias{climaterisk_zarc}
\title{Import and compare ZARC planting-risk tables}
\description{
Imports a schema-compatible bundled fixture, a local CSV, or a registered
official MAPA ZARC Tábua de Risco resource. Package-derived sowing windows are
never presented as official ZARC calculations.
}
\usage{
climaterisk_zarc(
  source = c("bundled", "file", "official"),
  path = NULL,
  crop = NULL,
  uf = NULL,
  municipality = NULL,
  soil_class = NULL,
  cycle_group = NULL,
  season = NULL,
  compare = NULL,
  cache = TRUE,
  ...
)
}
\arguments{
\item{source}{One of \code{bundled}, \code{file}, or \code{official}.}
\item{path}{Local CSV path for \code{source="file"} or explicit official URL override
for \code{source="official"}.}
\item{crop}{Crop name or official crop code filter.}
\item{uf}{Brazilian state abbreviation filter.}
\item{municipality}{Municipality name filter.}
\item{soil_class}{Official soil code or Arenoso, Textura Media, Argiloso, AD1 through
AD6.}
\item{cycle_group}{Official cycle code, Perene, Semiperene, or Grupo I through Grupo
VI.}
\item{season}{Season in \code{YYYY/YYYY} form.}
\item{compare}{Optional \code{acr_sowing} result for planting-window inclusion
comparison.}
\item{cache}{Cache an optional official download in the R user cache.}
\item{...}{Reserved for later ZARC schema extensions.}
}
\value{
An S3 \code{acr_zarc} object containing filtered wide and long ZARC tables,
source metadata, filters, optional sowing-window comparison, agreement
summary, interpretation safeguards and provenance.
}
\details{
For an \code{acr_sowing} comparison, agreement means only that the package
feasibility classification and the presence or absence of the corresponding
ZARC decendio are the same. It does not imply methodological equivalence and
does not reproduce official ZARC.
}
\references{
Ministerio da Agricultura e Pecuaria (MAPA), Brazil.
Zoneamento Agricola de Risco Climatico (ZARC), Tabua de Risco
(open-data portal). The bundled fixture is synthetic and is not an
official ZARC recommendation.
}
\seealso{
\code{\link{climaterisk_sowing}}, \code{\link{climaterisk_report}}

Extended executable examples are installed
in \file{inst/examples/climaterisk_zarc.R}.
}
\examples{
z <- climaterisk_zarc(source = "bundled", crop = "MILHO_DEMO",
                      uf = "PB", municipality = "MUNICIPIO_DEMO",
                      soil_class = "AD4", cycle_group = "Grupo I",
                      season = "2026/2027")
summary(z)
}
