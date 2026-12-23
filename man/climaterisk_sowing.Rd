\name{climaterisk_sowing}
\alias{climaterisk_sowing}
\title{Evaluate probabilistic crop sowing windows}
\usage{climaterisk_sowing(x, crop = NULL, hazards = NULL,
 sowing_dates = NULL, constraints = NULL, objectives = NULL,
 completion_min = NULL, pareto = TRUE, weights = NULL,
 uncertainty = NULL, backend = "auto", ...)}
\arguments{
\item{x}{An \code{acr_weather} object or an \code{AcrPlan}.}
\item{crop}{An \code{AcrCrop}; may be inherited from a plan.}
\item{hazards}{List of \code{AcrHazard} definitions; may be inherited from a plan.}
\item{sowing_dates}{At least two candidate sowing dates or \code{MM-DD} strings.}
\item{constraints}{Explicit hard constraints as metric/operator/value rules.}
\item{objectives}{Objective directions as \code{minimize} or \code{maximize}. By default
completion is maximized and each hazard probability is minimized.}
\item{completion_min}{Optional explicit lower bound for completion probability.}
\item{pareto}{Whether to identify Pareto-efficient feasible dates.}
\item{weights}{Optional explicit named objective weights. No weighted utility is
calculated when NULL.}
\item{uncertainty}{Optional uncertainty specification stored for a later explicit
uncertainty call.}
\item{backend}{Backend routing policy; auto/native in 0.7.0.}
\item{...}{Optional deadline, fatal hazards, or water-balance inputs described in the
function documentation.}
}
\value{An \code{acr_sowing} object containing candidate metrics, hazard risk matrix,
completion results, constraints, evaluability and feasibility flags, Pareto status,
optional explicit weighted utility among feasible candidates, and window summaries that
separate evaluable coverage from feasibility.}
\description{Evaluates candidate sowing dates without collapsing risk into an
undocumented score. Hard constraints are applied first, then Pareto dominance; weighted
utility is optional and requires user-supplied weights.}
\references{
Pareto, V. (1896). Cours d'economie politique. Rouge.
(Non-dominated solutions are used here only with declared objectives
and constraints; no preference is inferred.)

Wilson, E. B. (1927). Probable inference, the law of
succession, and statistical inference. Journal of the American
Statistical Association, 22(158), 209-212.
}
\seealso{
\code{\link{climaterisk_completion}}, \code{\link{climaterisk_compare}},
\code{\link{climaterisk_zarc}}

Extended executable examples are installed
in \file{inst/examples/climaterisk_sowing.R}.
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
dry <- climaterisk_hazard(
  "vegetative dry spell", "dry_spell", threshold = 1,
  duration = 7, vulnerability = list(vegetative = 1),
  hazard_id = "dry_vegetative")
sw <- climaterisk_sowing(
  w, crop, list(heat, dry),
  c("01-15", "02-01", "02-15", "03-01"),
  completion_min = 0.75, deadline = 120)
sw$window
}
