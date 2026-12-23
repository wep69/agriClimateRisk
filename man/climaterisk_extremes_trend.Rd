\name{climaterisk_extremes_trend}
\alias{climaterisk_extremes_trend}
\title{Non-stationary GEV extremes with covariate trend and horizon risk}
\description{Fits a GEV distribution to block maxima with linear covariate
effect on location \code{mu = mu0 + mu1*(covariate-centre)} and optionally on
\code{log sigma}, by native maximum likelihood (multi-start). The stationary
model is fitted alongside (likelihood-ratio test, AIC). Return levels are at a
declared evaluation covariate (default: maximum observed) with
parametric-bootstrap percentile intervals, MC-SEs and counted refit failures.}
\usage{
climaterisk_extremes_trend(x, covariate = NULL,
  return_periods = c(10, 20, 50), eval_covariate = NULL, horizon = 30L,
  horizon_covariates = NULL, sigma_trend = FALSE, conf = 0.95,
  bootstrap = 499L, seed = 20261223L, min_years = 20L,
  warn_years = 30L, ...)
}
\arguments{
\item{x}{Numeric block maxima, one per block/year. NA is an error.}
\item{covariate}{Numeric covariate per block (e.g. year); default
\code{1:length(x)}, declared.}
\item{return_periods}{Return periods in blocks (>1).}
\item{eval_covariate}{Covariate value for return levels.}
\item{horizon}{Future blocks in the horizon trajectory.}
\item{horizon_covariates}{Optional explicit trajectory of length
\code{horizon}; default extrapolates by the median observed step.}
\item{sigma_trend}{Also fit a trend in \code{log sigma}.}
\item{conf}{Interval level.}
\item{bootstrap}{Parametric-bootstrap replicates (0 disables intervals,
declared).}
\item{seed}{Integer seed; caller RNG preserved.}
\item{min_years}{Error below this many blocks (default 20, floor 10).}
\item{warn_years}{Warn below this many blocks (default 30).}
\item{...}{Reserved; must be empty.}}
\details{For the declared horizon trajectory the output gives cumulative
exceedance probability and expected exceedances for each return level, and a
PER-type level defined explicitly as the constant level \code{z} with
\code{prod_t G_t(z) = (1-1/T)^H} over the horizon: a plug-in analogue in the
spirit of the predictive equivalent reliability level of Barbaux et al.
(2025), \emph{not} their Bayesian predictive PER (which also integrates
parameter uncertainty); no exact equivalence is claimed. Short series (<30
blocks) warn: shape and rare levels are unstable and typically biased low. A
fitted trend extrapolated over the horizon is an assumption, not evidence.}
\value{An \code{acr_extremes_trend} object: \code{parameters}, \code{lr_test},
\code{return_levels}, \code{horizon}, \code{data}, \code{settings},
\code{diagnostics}, \code{provenance}.}
\seealso{\code{\link{climaterisk_extremes}}, \code{\link{climaterisk_pot}}}
\references{Coles, S. (2001). \emph{An Introduction to Statistical Modeling of
Extreme Values}. Springer. Barbaux, M. et al. (2025). \emph{Weather and Climate
Extremes}. doi:10.1016/j.wace.2025.100807 (definition adapted as plug-in
analogue; see Details).}
\examples{
# Extended examples: inst/examples/climaterisk_extremes_trend.R
set.seed(1)
years <- 1985:2024
maxima <- 34 + 0.05 * (years - 1985) + rnorm(length(years), 0, 1.8)
fit <- climaterisk_extremes_trend(maxima, covariate = years,
                                  return_periods = c(10, 20),
                                  horizon = 20, bootstrap = 99)
fit$lr_test
fit$return_levels
fit$horizon
}
