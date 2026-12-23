\name{climaterisk_uncertainty}
\alias{climaterisk_uncertainty}
\title{Propagate uncertainty in agroclimatic risk results}
\description{Bootstrap resamples year clusters jointly across all strata
(site, sowing, stage, hazard), preserving pairing; the estimand is the
stratum-specific probability, never P(event in some stage). Reported
bootstrap intervals are Wilson intervals on the original counts (exact
coverage 0.914-0.979 at nominal 95\% on the validated small-n/small-p grid);
aligned cluster-bootstrap draws are retained for contrasts with \code{sd}
and finite-draw \code{mc_se}. Ensemble summaries pool members:
\code{n_draws} is the number of members and lower/median/upper are
between-member dispersion quantiles, not a confidence interval.
Decomposition (\code{method="decompose"}) reports
degrees-of-freedom-corrected variance components:
\code{between_fraction_corrected} is centred near 0 under a pure-noise
null, the raw fraction carries its null expectation \code{(g-1)/(N-1)}, and
\code{between_fraction_jackknife_se} is a delete-one-group jackknife SE
(groups are the independent units; \code{NA} with the reason in
\code{status} when no valid jackknife exists, e.g. fewer than 3 groups).
GCM/SSP confounding or nesting (each GCM under a single SSP) is flagged in
\code{status} and \code{diagnostics$design_flags}; fractions are not
additive across sources, and the SE is a scale, not a Wald interval
calibration at small group counts.}
\usage{
climaterisk_uncertainty(
  object,
  sources = NULL,
  method = c("bootstrap", "monte_carlo", "ensemble", "decompose"),
  R = 1000L,
  block_length = NULL,
  distributions = NULL,
  conf = 0.95,
  seed = 20260831L,
  parallel = FALSE,
  ...
)
}
\arguments{
\item{object}{Supported result object, or a compatible result list for ensemble spread.}
\item{sources}{Uncertainty sources, validated per method: bootstrap
\code{"years"}, ensemble \code{"members"}, Monte Carlo \code{"parameters"},
decompose any of \code{"gcm"}, \code{"member"}, \code{"ssp"}. \code{NULL}
selects the method's sources.}
\item{method}{Bootstrap, Monte Carlo, ensemble, or scenario variance decomposition.}
\item{R}{Number of bootstrap or Monte Carlo draws (minimum 200).}
\item{block_length}{Optional circular moving-block length in years for bootstrap.}
\item{distributions}{Named Monte Carlo distribution specifications; parameters must be
scalar finite.}
\item{conf}{Interval level.}
\item{seed}{Recorded reproducibility seed (integer); the caller's RNG stream is
preserved.}
\item{parallel}{Must be FALSE pending cross-platform validation.}
\item{...}{Monte Carlo \code{recompute} function or ensemble \code{metric}.}}
\value{An S3 \code{acr_uncertainty} object with \code{summary} (including
\code{mc_se}, \code{interval_method} and \code{status}), aligned
\code{draws} where applicable, and \code{diagnostics} declaring the
estimand, resampling unit and interval method. For decomposition, the
summary contains degrees-of-freedom-corrected variance components;
\code{between_fraction_corrected} is centred near 0 under a pure-noise null
and fractions are not additive across sources.}
\references{
Efron, B. and Tibshirani, R. J. (1993). An Introduction to
the Bootstrap. Chapman and Hall/CRC.

Wilson, E. B. (1927). Probable inference, the law of
succession, and statistical inference. Journal of the American
Statistical Association, 22(158), 209-212.

Hawkins, E. and Sutton, R. (2009). The potential to narrow
uncertainty in regional climate predictions. Bulletin of the
American Meteorological Society, 90(8), 1095-1107.
}
\seealso{
\code{\link{climaterisk_probability}}, \code{\link{climaterisk_scenario}},
\code{\link{climaterisk_bayes_risk}}

Extended executable examples are installed
in \file{inst/examples/climaterisk_uncertainty.R}.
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
u <- climaterisk_uncertainty(r, method = "bootstrap", R = 200,
                             seed = 1)
u$summary
}
