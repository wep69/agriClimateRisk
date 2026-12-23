\name{climaterisk_table}
\alias{climaterisk_table}
\title{Build an interpretation table for a result object}
\usage{
climaterisk_table(x, threshold = NULL, language = c("en", "pt-BR"), ...)
}
\arguments{
\item{x}{An \code{acr_risk}, \code{acr_completion}, \code{acr_sowing},
\code{acr_compound}, \code{acr_event} (return levels), \code{acr_scenario},
\code{acr_uncertainty}, \code{acr_forecast}, or \code{acr_bayes} object (posterior HDI
rows labelled \code{interval_type="posterior_hdi"}, never merged with frequentist
confidence intervals; the reading is the object's three-way Bayes-vs-ROPE reading --
\code{above_rope} / \code{below_rope} / \code{inconclusive_vs_rope} -- against the ROPE
around the reference threshold, never "entirely above/below" the point threshold when
that reading is inconclusive).}
\item{threshold}{Optional single finite declared decision threshold. Outside [0,1]
errors for probability quantities, including bootstrap/ensemble/Monte Carlo estimates on
a probability scale. \code{NULL} applies no decision rule, except stored sowing
constraints, the zero-change reference for scenario deltas, and the calibration
reference for forecast bins. A supplied threshold is always used as the reference (for
forecast bins it replaces the calibration reference, which is reported in
\code{n_detail}); it is never silently ignored. For \code{acr_bayes}, \code{NULL} uses
the stored threshold and its ROPE; a supplied \code{threshold} recentres the ROPE (same
stored \code{rope_delta}) on it for the three-way reading, while \code{P(p > threshold)}
/ \code{P(ROPE)} / \code{pd} in \code{n_detail} remain the stored quantities and are
labelled as such. Decompose strata include \code{sowing_key}.}
\item{language}{\code{en} or \code{pt-BR} for the reading text.}
\item{...}{Reserved; must be empty.}
}
\value{A tibble with estimate, interval (labelled by kind: confidence interval,
between-member dispersion, sensitivity dispersion/bounds, or none), declared reference,
difference (percentage points for probabilities), \code{mc_se}, denominator \code{n},
status, and a rule-based non-causal reading. Missing estimates stay explicit \code{NA}.}
\description{Re-presents a computed result as an interpretation table without
recomputing anything and without recommending action in the absence of a declared
threshold.}
\references{
Wilson, E. B. (1927). Probable inference, the law of
succession, and statistical inference. Journal of the American
Statistical Association, 22(158), 209-212.

Okabe, M. and Ito, K. (2008). Color universal design (CUD):
how to make figures and presentations that are friendly to
colorblind people. (Palette used redundantly with symbol/line type.)
}
\seealso{
\code{\link{climaterisk_probability}}, \code{\link{plot.acr}},
\code{\link{climaterisk_report}}

Extended executable examples are installed
in \file{inst/examples/climaterisk_table.R}.
}
\examples{
w0 <- read.csv(system.file("extdata", "acr_demo_semiarid.csv",
                           package = "agriClimateRisk"))
w <- climaterisk_weather(
  w0, station = "station",
  variables = c(tmin = "tmin", tmax = "tmax", precip = "precip"),
  units = c(tmin = "degC", tmax = "degC", precip = "mm"))
ev <- climaterisk_extremes(
  w, climaterisk_hazard("heat", "heat", threshold = 36,
                        duration = 3))
r <- climaterisk_probability(ev, method = "wilson", min_n = 1)
climaterisk_table(r, threshold = 0.30)
}
