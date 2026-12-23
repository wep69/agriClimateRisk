\name{climaterisk_pot}
\alias{climaterisk_pot}
\title{Peaks-over-threshold GPD extremes with declustering and stability}
\description{Fits a generalised Pareto distribution to declustered
exceedances of a declared threshold (or quantile) by native maximum
likelihood. Declustering is by runs: exceedances separated by more than
\code{decluster_gap} consecutive non-exceedances form separate clusters and
only the cluster maximum enters the fit. Return levels use the cluster rate
per year. Threshold sensitivity is reported in \code{$stability} (shape
\code{xi}, modified scale \code{sigma_star = sigma - xi*threshold}, cluster
counts, reference level over a threshold grid). Intervals are
parametric-bootstrap percentile (including Poisson rate uncertainty) with
MC-SEs and counted failures.}
\usage{
climaterisk_pot(x, threshold = NULL, threshold_quantile = 0.95,
  decluster_gap = 3L, return_periods = c(10, 20, 50),
  obs_per_year = 365.25, stability_quantiles = seq(0.90, 0.99, by = 0.01),
  conf = 0.95, bootstrap = 499L, seed = 20261223L,
  min_clusters = 20L, ...)
}
\arguments{
\item{x}{Numeric series (e.g. daily maxima), at least 50 values. NA positions
are kept for runs and counted; values are never invented.}
\item{threshold}{Declared threshold; default from \code{threshold_quantile}.}
\item{threshold_quantile}{Quantile when \code{threshold} is \code{NULL}.}
\item{decluster_gap}{Consecutive non-exceedances separating clusters.}
\item{return_periods}{Return periods in years.}
\item{obs_per_year}{Observations per year (365.25 daily).}
\item{stability_quantiles}{Threshold grid for \code{$stability}.}
\item{conf}{Interval level.}
\item{bootstrap}{Bootstrap replicates (0 disables intervals, declared).}
\item{seed}{Integer seed; caller RNG preserved.}
\item{min_clusters}{Warn below this many clusters (default 20); error below 5.}
\item{...}{Reserved; must be empty.}}
\value{An \code{acr_pot} object: \code{parameters}, \code{return_levels},
\code{stability}, \code{clusters}, \code{settings}, \code{diagnostics},
\code{provenance}.}
\seealso{\code{\link{climaterisk_extremes}},
\code{\link{climaterisk_extremes_trend}}}
\references{Coles, S. (2001). \emph{An Introduction to Statistical Modeling of
Extreme Values}. Springer.}
\examples{
# Extended examples: inst/examples/climaterisk_pot.R
set.seed(2)
daily <- 30 + rexp(365 * 15, rate = 1 / 2.5)
fit <- climaterisk_pot(daily, threshold_quantile = 0.98,
                       return_periods = c(10, 20), bootstrap = 99)
fit$parameters
fit$return_levels
head(fit$stability)
}
