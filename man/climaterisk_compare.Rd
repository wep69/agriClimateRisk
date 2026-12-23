\name{climaterisk_compare}
\alias{climaterisk_compare}
\title{Compare cultivar, sowing, completion, or risk results}
\usage{climaterisk_compare(..., metric = c("risk", "completion", "window",
 "scenario_change"), align = c("intersection", "union"),
 rank = c("none", "pareto"), conf = 0.95, labels = NULL)}
\arguments{
\item{...}{Two or more compatible \code{acr_completion}, \code{acr_sowing},
\code{acr_risk}, or \code{acr_scenario} objects.}
\item{metric}{Completion, risk, sowing-window, or scenario-change target. For
\code{acr_scenario}, scenario change uses the ensemble mean delta while preserving
member-level results in the source objects.}
\item{align}{Intersection of common strata or union retaining unmatched strata in
descriptive output.}
\item{rank}{Optional Pareto ranking for sowing-result comparisons.}
\item{conf}{Comparison metadata interval level; existing source intervals are
preserved.}
\item{labels}{Optional unique labels for the compared objects.}
}
\value{An \code{acr_comparison} object with aligned results, descriptive contrasts,
hazard and sowing-decision definition audits, preserved source uncertainty information,
and optional ranking.}
\description{Aligns compatible result objects and audits hazard definitions before risk
comparison. Window and Pareto comparisons additionally require matching sowing-date
grids, hazards, objectives, and constraints. Descriptive differences are reported
relative to the first object; paired inferential intervals are not invented when their
design is unavailable.}
\references{
Pareto, V. (1896). Cours d'economie politique. Rouge.
(Non-dominated solutions are used here only with declared objectives
and constraints; no preference is inferred.)

Wilson, E. B. (1927). Probable inference, the law of
succession, and statistical inference. Journal of the American
Statistical Association, 22(158), 209-212.
}
\seealso{
\code{\link{climaterisk_completion}}, \code{\link{climaterisk_sowing}}

Extended executable examples are installed
in \file{inst/examples/climaterisk_compare.R}.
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
late <- climaterisk_crop(
  "maize", "late_demo",
  stages = data.frame(
    stage_id = c("emergence", "vegetative", "flowering",
                 "grain_fill", "maturity"),
    thermal_end = c(60, 180, 260, 360, 500)),
  thermal = list(tbase = 10, tupper = 30),
  metadata = list(max_cycle_days = 160),
  source = "synthetic teaching profile")
ce <- climaterisk_completion(w, crop, c("02-01", "03-01"),
                             deadline = 120)
cl <- climaterisk_completion(w, late, c("02-01", "03-01"),
                             deadline = 120)
climaterisk_compare(ce, cl, metric = "completion",
                    labels = c("early", "late"))
}
