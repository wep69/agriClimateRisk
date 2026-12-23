\name{climaterisk_plan}
\alias{climaterisk_plan}
\title{Define an auditable agriClimateRisk analysis plan}
\usage{climaterisk_plan(weather, crop = NULL, hazards = list(), sowing_dates = NULL,
 locations = NULL, years_members = NULL, scenario = NULL, uncertainty = NULL,
 backend = "auto", seed = NULL, strict = TRUE, metadata = list())}
\arguments{
\item{weather}{An \code{acr_weather}.}
\item{crop}{Optional \code{AcrCrop}.}
\item{hazards}{List of \code{AcrHazard} objects.}
\item{sowing_dates}{Optional candidate dates.}
\item{locations}{Optional locations.}
\item{years_members}{Optional years/members.}
\item{scenario}{Optional \code{AcrScenarioSpec} describing a climate-scenario analysis.}
\item{uncertainty}{Optional uncertainty specification.}
\item{backend}{Backend policy: \code{auto}, \code{native}, \code{qmap}, or
\code{xsdba}.}
\item{seed}{Optional seed.}
\item{strict}{Strict validation.}
\item{metadata}{Additional metadata.}
}
\value{An S7 \code{AcrPlan}.}
\description{Stores the immutable specification for a reproducible analysis.}

\details{Version 1.0.0 freezes and computes the plan hash from the complete crop,
hazard, sowing, scenario, uncertainty, backend, strictness, and seed semantics rather
than only a subset of hazard fields. This hash is used by the workflow cache to
invalidate scientifically changed plans.}
\references{
Vaughan, D. et al. S7: an object oriented system
successor to S3 and S4. R package. Specification objects only;
result objects remain S3 for interoperability.
}
\seealso{
\code{\link{AcrPlan}}, \code{\link{climaterisk_workflow}},
\code{\link{climaterisk_doctor}}

Extended executable examples are installed
in \file{inst/examples/climaterisk_plan.R}.
}
\examples{
w0 <- read.csv(system.file("extdata", "acr_demo_semiarid.csv",
                           package = "agriClimateRisk"))
w <- climaterisk_weather(
  w0, station = "station",
  variables = c(tmin = "tmin", tmax = "tmax", precip = "precip"),
  units = c(tmin = "degC", tmax = "degC", precip = "mm"))
crop <- climaterisk_crop(
  "maize", "demo",
  stages = data.frame(
    stage_id = c("emergence", "vegetative", "flowering",
                 "grain_fill", "maturity"),
    thermal_end = c(50, 150, 200, 250, 300)),
  thermal = list(tbase = 10, tupper = 30),
  metadata = list(max_cycle_days = 120),
  source = "synthetic teaching profile")
heat <- climaterisk_hazard(
  "flowering heat", "heat", threshold = 36, duration = 2,
  vulnerability = list(flowering = 1), hazard_id = "heat_flowering")
plan <- climaterisk_plan(w, crop, list(heat),
                         sowing_dates = c("01-15", "02-01"),
                         seed = 1)
plan
}
