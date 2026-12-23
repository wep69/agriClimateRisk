\name{climaterisk_conformal}
\alias{climaterisk_conformal}
\title{Split and recency-weighted conformal intervals, by stage/group}
\description{Distribution-free prediction intervals from calibration residuals
\code{|outcome-prediction|}: \code{prediction +/- q} with split-conformal
\code{q} the \code{ceil((n_cal+1)(1-alpha))}-th smallest score. With
\code{method="weighted"}, scores carry recency weights
\code{decay^(reference_time-time)} in the weighted-exchangeability form of
Tibshirani et al. (2019), including the test point's weight as an atom at
infinity; \code{decay} must be declared. Groups (typically phenological
stages) get their own quantile when calibration \code{n} allows, otherwise a
declared pooled fallback with warning. Empirical coverage is reported overall
and per group when test outcomes are supplied (evaluation only).}
\usage{
climaterisk_conformal(data, alpha = 0.10, method = c("split", "weighted"),
  decay = NULL, group_col = "group", time_col = "time",
  min_calibration = 20L, outcome_type = c("continuous", "probability"), ...)
}
\arguments{
\item{data}{Data frame with \code{prediction}, \code{outcome} (may be NA for
test rows), \code{split} (\code{"calibration"}/\code{"test"}), optionally
group/time columns.}
\item{alpha}{Miscoverage level; target coverage \code{1-alpha}.}
\item{method}{\code{"split"} or \code{"weighted"}.}
\item{decay}{Declared per-time-unit recency decay in (0,1] (weighted only).}
\item{group_col, time_col}{Column names; \code{NULL} disables.}
\item{min_calibration}{Minimum calibration rows for a group quantile.}
\item{outcome_type}{\code{"continuous"} or \code{"probability"} (binary
outcome, intervals clipped to [0,1], labelled residual intervals).}
\item{...}{Reserved; must be empty.}}
\details{The guarantee is marginal coverage at least \code{1-alpha} under
exchangeability of calibration and test cases. Climate non-stationarity breaks
exchangeability: past-calibrated intervals can undercover a shifted future,
and recency weighting helps only under its declared weight model. The caveat
is stored in \code{$diagnostics$guarantee} and printed; measured coverage
under a trend is in the Fase 3 calibration report.}
\value{An \code{acr_conformal} object: \code{intervals}, \code{coverage},
\code{quantiles}, \code{settings}, \code{diagnostics}, \code{provenance}.}
\seealso{\code{\link{climaterisk_forecast}}}
\references{Vovk, V., Gammerman, A. & Shafer, G. (2005). \emph{Algorithmic
Learning in a Random World}. Springer. Tibshirani, R. J. et al. (2019).
Conformal prediction under covariate shift. \emph{NeurIPS} 32. Lei, J. et al.
(2018). Distribution-free predictive inference for regression. \emph{JASA}
113:1094-1111.}
\examples{
# Extended examples: inst/examples/climaterisk_conformal.R
set.seed(4)
mk <- function(n, stage, split) data.frame(
  prediction = rnorm(n, 30, 2), group = stage, split = split)
cal <- mk(120, "flowering", "calibration")
cal$outcome <- cal$prediction + rnorm(nrow(cal), 0, 1.5)
tst <- mk(60, "flowering", "test")
tst$outcome <- tst$prediction + rnorm(nrow(tst), 0, 1.5)
fit <- climaterisk_conformal(rbind(cal, tst), alpha = 0.10)
fit$coverage
head(fit$intervals)
}
