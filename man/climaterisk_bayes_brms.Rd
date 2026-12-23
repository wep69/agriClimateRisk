\name{climaterisk_bayes_brms}
\alias{climaterisk_bayes_brms}
\title{Hierarchical logistic stage risk via brms (optional, Suggests)}
\description{Full-Bayes counterpart of \code{\link{climaterisk_bayes_risk}}:
hierarchical logistic model \code{events | trials(n) ~ 1 + (1|group...)}
fitted with \pkg{brms} (Stan), propagating hyperparameter uncertainty. Priors
are explicit and fitted at two declared intercept scales as sensitivity;
group sds get \code{exponential(1)} priors. R-hat, ESS and divergences are
mandatory output with flags. Without \pkg{brms} (Suggests) the function errors
with installation guidance; no substitute is run silently.}
\usage{
climaterisk_bayes_brms(data, group = "stage_id", threshold = 0.20,
  rope_delta = 0.02, conf = 0.95, prior_scales = c(1, 2.5),
  chains = 4L, iter = 4000L, seed = 20261223L, ...)
}
\arguments{
\item{data}{Data frame with \code{events}, \code{n} and grouping columns.}
\item{group}{Grouping columns for random intercepts.}
\item{threshold, rope_delta, conf}{As in \code{\link{climaterisk_bayes_risk}}.}
\item{prior_scales}{Two intercept prior scales (sensitivity is mandatory).}
\item{chains, iter}{MCMC chains/iterations per fit; never silently reduced.}
\item{seed}{Integer seed passed to brms.}
\item{...}{Reserved; must be empty.}}
\value{An \code{acr_bayes_brms} object: \code{summary} (per prior scale x group
level, probability scale: mean/median/sd, posterior HDI,
\code{P(p>threshold)}, \code{P(ROPE)}, bilateral \code{pd}, MC-SE floored at
\code{1/draws}), \code{diagnostics} (max R-hat, min ESS, divergences, flags),
\code{settings}, \code{provenance}.}
\seealso{\code{\link{climaterisk_bayes_risk}}}
\references{Burkner, P.-C. (2017). brms: an R package for Bayesian multilevel
models using Stan. \emph{Journal of Statistical Software} 80:1-28.}
\examples{
# Extended examples: inst/examples/climaterisk_bayes_brms.R
counts <- data.frame(stage_id = rep(c("flowering", "grain_fill"), each = 6),
                     events = c(2, 3, 1, 4, 2, 3, 0, 1, 2, 1, 0, 2),
                     n = rep(20, 12))
# The fit compiles Stan models and takes minutes, so it runs
# only on explicit opt-in (declared, never silent): set
# ACR_RUN_BRMS_EXAMPLE=true with brms installed. The data
# preparation above and the guard below always run.
if (requireNamespace("brms", quietly = TRUE) &&
    identical(Sys.getenv("ACR_RUN_BRMS_EXAMPLE"), "true")) {
  fit <- climaterisk_bayes_brms(counts, group = "stage_id")
  fit$summary
  fit$diagnostics
} else {
  message("brms example not run (declared): install brms and ",
          "set ACR_RUN_BRMS_EXAMPLE=true to fit; the fit ",
          "compiles Stan models and takes minutes. ",
          "climaterisk_bayes_risk() is the dependency-free ",
          "alternative.")
}
}
