\name{climaterisk_compound}
\alias{climaterisk_compound}
\title{Evaluate compound agroclimatic hazards}
\description{Cases are common valid exposures sharing site, year, sowing and
(when stage-aligned) stage. \code{joint_summary} is stratified by
site/sowing/stage and reports the joint probability with a Wilson interval,
the marginal-product expectation under case-level independence, the
both-occurred probability, and the conditional probability
P(compound match within relation/window | first hazard occurred) with an
interval. Dependence output adds phi and odds-ratio intervals; phi measures
case-level co-occurrence, not temporal overlap. Gap semantics: concurrent
gap is max(0, latest start - earliest end) (adjacent = 1); sequential gap is
next start - previous end in [0, window] (same-day = 0, adjacent = 1).
Copula modeling is not enabled in this function; empirical
dependence with intervals is the supported inference here and its
limitation is declared in diagnostics. For copula dependence with
tail-dependence reporting use \code{\link{climaterisk_dependence}}.}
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
  conf = 0.95,
  ...
)
}
\arguments{
\item{x}{List of at least two \code{acr_event} objects.}
\item{relation}{Concurrent, sequential, or conditional relation.}
\item{window}{Non-negative day tolerance/gap (see Description).}
\item{order}{Explicit hazard-ID order for sequential/conditional analysis.}
\item{method}{Native logical/empirical/run matching. Copula is not activated.}
\item{copula_family}{Reserved copula-family label.}
\item{stage}{Optional stage-ID filter.}
\item{backend}{Native backend.}
\item{conf}{Interval level for joint/conditional/dependence intervals.}
\item{...}{Must be empty.}}
\value{An S3 object of class \code{acr_compound} with matched events, valid
compound cases, stratified joint summary, marginal/dependence diagnostics
with intervals, and provenance.}
\references{
Zscheischler, J. et al. (2018). Future climate risk from
compound events. Nature Climate Change, 8, 469-477.

Wilson, E. B. (1927). Probable inference, the law of
succession, and statistical inference. Journal of the American
Statistical Association, 22(158), 209-212.
}
\seealso{
\code{\link{climaterisk_extremes}}, \code{\link{climaterisk_probability}},
\code{\link{climaterisk_dependence}}

Extended executable examples are installed
in \file{inst/examples/climaterisk_compound.R}.
}
\examples{
w0 <- read.csv(system.file("extdata", "acr_demo_semiarid.csv",
                           package = "agriClimateRisk"))
w <- climaterisk_weather(
  w0, station = "station",
  variables = c(tmin = "tmin", tmax = "tmax", precip = "precip"),
  units = c(tmin = "degC", tmax = "degC", precip = "mm"))
heat_ev <- climaterisk_extremes(
  w, climaterisk_hazard("heat", "heat", threshold = 36,
                        duration = 3, hazard_id = "heat36"))
dry_ev <- climaterisk_extremes(
  w, climaterisk_hazard("dry spell", "dry_spell", threshold = 1,
                        duration = 7, hazard_id = "dry7"))
cp <- climaterisk_compound(list(heat_ev, dry_ev),
                           relation = "concurrent")
cp$joint_summary
cp$dependence
}
