\name{climaterisk_bayes_risk}
\alias{climaterisk_bayes_risk}
\title{Bayesian stage risk with beta-binomial partial pooling}
\description{Estimates the event probability of each stratum (typically a
phenological stage) from counts \code{events} out of \code{n} exposures, with a
beta-binomial hierarchy \code{Beta(mu*kappa, (1-mu)*kappa)} so small-\code{n}
strata borrow strength (partial pooling). With
\code{prior="empirical_bayes"} (default) \code{mu} and \code{kappa} maximise the
marginal beta-binomial likelihood penalised by a declared hyperprior
\code{log(kappa) ~ Normal(log(5), 1)} (the unpenalised MLE sends kappa to
infinity under homogeneous strata and collapses every HDI; measured coverage
0.30 at nominal 95\%): empirical Bayes, declared as such, with
hyperparameter uncertainty not propagated (see
\code{\link{climaterisk_bayes_brms}} for full Bayes). \code{prior="fixed"} uses
declared \code{prior_mu}/\code{prior_kappa}; \code{"jeffreys"}/\code{"uniform"}
are independent Beta(0.5,0.5)/Beta(1,1) with no pooling. A single stratum
cannot identify a hierarchy and falls back to Jeffreys with a warning.}
\usage{
climaterisk_bayes_risk(x, threshold = 0.20, rope_delta = 0.02, conf = 0.95,
  prior = c("empirical_bayes", "fixed", "jeffreys", "uniform"),
  prior_mu = NULL, prior_kappa = NULL, draws = 20000L,
  seed = 20261223L, group_cols = NULL, ...)
}
\arguments{
\item{x}{Data frame with \code{events}/\code{n} columns (one row per stratum),
or an \code{acr_risk} object (groups with \code{n=0} error; never silently
dropped).}
\item{threshold}{Declared decision threshold (default 0.20; always reported).}
\item{rope_delta}{ROPE half-width around \code{threshold} (default 0.02).}
\item{conf}{HDI level.}
\item{prior}{Prior/hierarchy choice (see Description).}
\item{prior_mu, prior_kappa}{Declared prior mean/concentration for
\code{prior="fixed"}.}
\item{draws}{Posterior draws per stratum for \code{P(p>threshold)}, ROPE and
\code{pd}; mean/median/sd/HDI are analytic beta quantities.}
\item{seed}{Integer seed; caller RNG preserved.}
\item{group_cols}{Optional stratum label columns for data-frame input.}
\item{...}{Reserved; must be empty.}}
\details{Every stratum is also reported under at least two further priors in
\code{$sensitivity} (empirical Bayes: \code{kappa/2}, \code{2*kappa}, Jeffreys,
uniform). Sensitivity draws reuse the same \code{seed} for every prior
(common random numbers), so differences across priors are not Monte Carlo
noise from independent streams; this is declared, not incidental. The
interval is a highest-density interval labelled
\code{interval_type="posterior_hdi"}: a posterior credible interval, never a
frequentist confidence interval, and \code{\link{climaterisk_table}} keeps the
label distinct. \code{prob_above_threshold} is from posterior draws with
Monte Carlo SE floored at \code{1/draws} and flagged when floored (exact beta
value alongside). \code{prob_rope} is posterior mass in
\code{[threshold-rope_delta, threshold+rope_delta]}. \code{pd} is the bilateral
probability of direction \code{max(P(p>threshold), P(p<threshold))} in
[0.5,1]; it is not a p-value. The three-way \code{reading} is
\code{"above_rope"}/\code{"below_rope"} only when the whole HDI lies outside
the ROPE, otherwise \code{"inconclusive_vs_rope"}. NA counts, \code{n<1} and
\code{events>n} are errors. Measured HDI calibration at small \code{n} is in
the Fase 3 report/NEWS; nominal coverage is not promised where simulation
shows undercoverage (empirical-Bayes pooling under strong heterogeneity).}
\value{An \code{acr_bayes} object: \code{summary} (counts, raw frequency, prior
shapes, posterior mean/median/sd, HDI, \code{P(p>threshold)} with MC-SE,
\code{P(ROPE)}, \code{pd}, shrinkage weight, reading, status),
\code{sensitivity}, \code{draws}, \code{prior}, \code{settings},
\code{diagnostics}, \code{provenance}.}
\seealso{\code{\link{climaterisk_probability}}, \code{\link{climaterisk_table}},
\code{\link{climaterisk_bayes_brms}}}
\references{Gelman, A. et al. (2013). \emph{Bayesian Data Analysis}, 3rd ed.
CRC Press. Kruschke, J. K. (2018). Rejecting or accepting parameter values in
Bayesian estimation. \emph{AMPPS} 1:270-280. Makowski, D. et al. (2019).
Indices of effect existence and significance in the Bayesian framework.
\emph{Frontiers in Psychology} 10:2767.}
\examples{
# Extended examples: inst/examples/climaterisk_bayes_risk.R
counts <- data.frame(stage_id = c("emergence", "flowering", "grain_fill"),
                     events = c(1, 6, 3), n = c(20, 20, 20))
fit <- climaterisk_bayes_risk(counts, threshold = 0.20, draws = 4000)
fit$summary[, c("stratum", "events", "n", "posterior_mean",
                "hdi_lower", "hdi_upper", "prob_above_threshold",
                "reading")]
}
