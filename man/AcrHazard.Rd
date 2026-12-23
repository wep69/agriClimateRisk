\name{AcrHazard}
\alias{AcrHazard}
\title{Formal agroclimatic hazard specification}
\description{S7 class used to store a validated hazard definition. Construct with
\code{climaterisk_hazard()}.}
\format{An S7 class object.}
\usage{
AcrHazard(
  hazard_id,
  name,
  type,
  variable,
  direction,
  threshold,
  duration,
  aggregation,
  parameters,
  vulnerability,
  reference,
  metadata
)
}
\arguments{
\item{hazard_id}{Single non-empty hazard identifier.}
\item{name}{Hazard name.}
\item{type}{One of heat, frost, dry_spell, water_deficit, water_excess,
harvest_rain, disease_favorable, lodging_proxy, custom.}
\item{variable}{Weather/balance variable the rule reads.}
\item{direction}{above, below, at_or_above or at_or_below.}
\item{threshold}{Single finite threshold (multivariate hazards store
clauses in parameters instead).}
\item{duration}{Positive integer run duration.}
\item{aggregation}{Severity aggregation label.}
\item{parameters}{List of extra parameters; multivariate hazards require
parameters$clauses with at least two clauses.}
\item{vulnerability}{List of stage vulnerability weights.}
\item{reference}{Reference or user-rule label.}
\item{metadata}{List of additional metadata.}
}
\references{
Vaughan, D. et al. S7: an object oriented system
successor to S3 and S4. R package. Specification objects only;
result objects remain S3 for interoperability.

IPCC (2021). Climate Change 2021: The Physical Science Basis.
Annex VI: Climatic impact-driver and extreme indices. Cambridge
University Press.
}
\seealso{
\code{\link{climaterisk_hazard}}, \code{\link{climaterisk_extremes}},
\code{\link{climaterisk_compound}}
}
\examples{
heat <- climaterisk_hazard(
  "flowering heat", "heat", threshold = 36, duration = 2,
  vulnerability = list(flowering = 1), hazard_id = "heat_flowering")
S7::S7_inherits(heat, AcrHazard)
heat@threshold
}
