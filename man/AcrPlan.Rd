\name{AcrPlan}
\alias{AcrPlan}
\title{Formal analysis plan class}
\description{S7 class used to freeze an auditable analysis recipe, including an optional
AcrScenarioSpec in the current version. Prefer \code{climaterisk_plan()} for
construction.}
\usage{
AcrPlan(
  weather,
  crop,
  hazards,
  sowing_dates,
  locations,
  years_members,
  scenario,
  uncertainty,
  backend,
  seed,
  strict,
  metadata
)
}
\arguments{
\item{weather}{An acr_weather object.}
\item{crop}{NULL or an AcrCrop.}
\item{hazards}{List of AcrHazard objects.}
\item{sowing_dates}{Candidate sowing dates.}
\item{locations}{Location filter.}
\item{years_members}{Year/member filter.}
\item{scenario}{NULL or an AcrScenarioSpec.}
\item{uncertainty}{Uncertainty specification.}
\item{backend}{Single non-empty backend label.}
\item{seed}{NULL or one finite seed.}
\item{strict}{Single non-missing logical.}
\item{metadata}{List of additional metadata.}
}
\references{
Vaughan, D. et al. S7: an object oriented system
successor to S3 and S4. R package. Specification objects only;
result objects remain S3 for interoperability.
}
\seealso{
\code{\link{climaterisk_plan}}, \code{\link{climaterisk_workflow}},
\code{\link{climaterisk_doctor}}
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
                         sowing_dates = "02-01", seed = 1)
S7::S7_inherits(plan, AcrPlan)
}
