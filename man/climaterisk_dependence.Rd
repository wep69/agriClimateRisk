\name{climaterisk_dependence}
\alias{climaterisk_dependence}
\title{Compound dependence between two hazards via bivariate copulas}
\description{Quantifies joint exceedance of two paired continuous hazards
beyond independence or either hazard alone. Gaussian, Frank, Clayton and
Gumbel copulas are fitted by native maximum likelihood on pseudo-observations
\code{rank/(n+1)} (no external copula package). Family choice is by AIC and is
declared as selection, not truth: all families, AIC weights, implied Kendall
tau and tail-dependence \code{lambda_L}/\code{lambda_U} are reported. Gaussian
and Frank have exactly zero tail dependence; when the selected family has
\code{lambda_U=0} the function warns explicitly.}
\usage{
climaterisk_dependence(x, y = NULL, quantile = 0.90,
  families = c("gaussian", "frank", "clayton", "gumbel"), conf = 0.95,
  bootstrap = 999L, seed = 20261223L,
  labels = c("hazard_1", "hazard_2"), ...)
}
\arguments{
\item{x}{Numeric vector, or data frame with two numeric columns.}
\item{y}{Numeric vector paired with \code{x}.}
\item{quantile}{Marginal exceedance quantile(s), one or two in (0,1).}
\item{families}{Copula families to fit.}
\item{conf}{Interval level.}
\item{bootstrap}{Paired-bootstrap replicates; families re-selected inside
each replicate (selection uncertainty included). 0 disables.}
\item{seed}{Integer seed; caller RNG preserved.}
\item{labels}{Hazard labels.}
\item{...}{Reserved; must be empty.}}
\details{Joint exceedance at the declared quantiles is reported per family,
for the selected family with bootstrap interval and MC-SE, empirically with a
Wilson interval, and under independence, with increment/ratio over
independence and conditional probability given the first hazard. Clayton and
Gumbel here model positive dependence only. Heavy ties warn; no jitter is
applied silently. Fewer than 20 complete pairs errors; fewer than 50 warns.}
\value{An \code{acr_dependence} object: \code{families}, \code{joint},
\code{pseudo}, \code{settings}, \code{diagnostics}, \code{provenance}.}
\seealso{\code{\link{climaterisk_compound}}}
\references{Nelsen, R. B. (2006). \emph{An Introduction to Copulas}, 2nd ed.
Springer. Joe, H. (2014). \emph{Dependence Modeling with Copulas}. CRC Press.}
\examples{
# Extended examples: inst/examples/climaterisk_dependence.R
set.seed(3)
n <- 120
z <- rnorm(n)
heat <- z + rnorm(n, 0, 0.7)
dry <- 0.8 * z + rnorm(n, 0, 0.7)
fit <- climaterisk_dependence(heat, dry, quantile = 0.90, bootstrap = 99)
fit$families
fit$joint
}
