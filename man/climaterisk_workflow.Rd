\name{climaterisk_workflow}
\alias{climaterisk_workflow}
\title{Execute an auditable agriClimateRisk workflow}
\usage{
climaterisk_workflow(
  plan,
  stages = TRUE,
  indices = TRUE,
  extremes = TRUE,
  probability = TRUE,
  completion = FALSE,
  sowing = FALSE,
  compound = FALSE,
  uncertainty = FALSE,
  map = FALSE,
  cache = FALSE,
  seed = NULL,
  ...
)
}
\arguments{
\item{plan}{An S7 \code{AcrPlan}.}
\item{stages}{Execute the phenology layer.}
\item{indices}{Execute climate/agrometeorological indices.}
\item{extremes}{Detect each hazard stored in \code{plan}.}
\item{probability}{Summarize probabilities for detected hazards. Requires
\code{extremes=TRUE}.}
\item{completion}{Evaluate crop-cycle completion.}
\item{sowing}{Evaluate candidate sowing dates.}
\item{compound}{Evaluate empirical compound hazards. Requires at least two hazards and
\code{extremes=TRUE}.}
\item{uncertainty}{Propagate uncertainty for a selected computed object.}
\item{map}{Create a spatial result from a selected workflow object.}
\item{cache}{Use a validated RDS cache keyed by plan hash, settings, version, and seed.}
\item{seed}{Optional non-negative integer workflow seed; defaults to \code{plan@seed}.}
\item{...}{Named step lists \code{stage_args}, \code{indices_args}, \code{balance_args},
\code{extremes_args}, \code{probability_args}, \code{completion_args},
\code{sowing_args}, \code{compound_args}, \code{uncertainty_args}, \code{map_args};
optional \code{cache_dir} and positive integer \code{chunk_size}.}
}
\value{An \code{acr_workflow} object with the input plan, dependency graph, every
intermediate result, elapsed time and object size per step, captured warnings, cache
metadata, and provenance.}
\description{Executes selected public agriClimateRisk functions as an auditable
sequential workflow. The current version preserves intermediate objects rather than
hiding
them in a monolithic pipeline.}
\details{The cache is never keyed only by a human-readable name. It includes the
\code{AcrPlan} hash, selected steps, step-specific arguments, package version, and seed.
A changed scientific definition therefore invalidates the cached result. Water-balance
hazards require explicit soil parameters in \code{balance_args}. Scenario analyses are
not silently executed from \code{AcrScenarioSpec} alone because future climate members
are not stored in \code{AcrPlan}.}
\references{
Pereira, W. E. and Pereira Martinez, M. H. (2026).
agriClimateRisk: Stage-Aware Agroclimatic Risk Analysis for Crops.
R package version 1.2.0 (see DESCRIPTION and NEWS).
}
\seealso{
\code{\link{climaterisk_plan}}, \code{\link{climaterisk_report}},
\code{\link{climaterisk_doctor}}

Extended executable examples are installed
in \file{inst/examples/climaterisk_workflow.R}.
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
                         sowing_dates = c("01-15", "02-01"))
flow <- climaterisk_workflow(plan, completion = TRUE,
                             probability = TRUE)
names(flow$results)
}
