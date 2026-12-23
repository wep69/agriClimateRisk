\name{climaterisk_bias_adjust}
\alias{climaterisk_bias_adjust}
\title{Bias adjustment with guardrails: QDM and CDF-t (QM only labelled)}
\description{Adjusts a future model series against historical observations and
the model's historical simulation. Default quantile delta mapping (QDM)
preserves the model's projected change at each quantile by construction;
\code{"cdft"} is the CDF-t transform by numerical inversion on an empirical
grid (declared approximation). CDF-t preservation is \strong{partial, not
total}: it does not promise the QDM quantile-delta identity, and in a
location-scale change (obs N(25, 2), model historical N(27, 3), model future
N(30, 3.6); mean signal +3) its adjusted mean signal is about 2.56, i.e.
roughly 85\% of the signal -- the theoretical value of the CDF-t definition
for that change, verified in the Fase 3 independent check, not an
implementation error. The label is therefore qualified:
\code{settings$trend_preservation =
"cdft_partial_signal_preservation_measured_in_signal"} (the legacy logical
\code{trend_preserving} stays \code{TRUE} for CDF-t/QDM and \code{FALSE} for
QM for compatibility, and must be read together with the qualified label),
and \code{$signal} reports the measured \code{preservation_ratio} /
\code{signal_distortion} for the actual series, which is the authoritative
number. Naive quantile mapping (\code{"qm"}) is explicit only,
labelled \code{trend_preserving=FALSE} and warns: QM does not preserve the
climate-change signal and is not a defensible default for projections. The
signal (future minus historical) is reported before/after for the mean and
declared quantiles. Adjustment is univariate: spells and multivariate
compound dependence are not preserved by construction; lag-1 autocorrelation
and run-length diagnostics and the limitation are stored in the output.}
\usage{
climaterisk_bias_adjust(obs_hist, mod_hist, mod_future,
  method = c("qdm", "cdft", "qm"), type = c("additive", "multiplicative"),
  signal_quantiles = c(0.5, 0.9, 0.95, 0.99), validate_split = FALSE, ...)
}
\arguments{
\item{obs_hist, mod_hist, mod_future}{Numeric series, at least 50 values, no
NA (NA errors rather than distorting quantiles silently).}
\item{method}{\code{"qdm"} (default), \code{"cdft"} or \code{"qm"}.}
\item{type}{\code{"additive"} or \code{"multiplicative"} (QDM only).}
\item{signal_quantiles}{Quantiles for the before/after signal report.}
\item{validate_split}{Temporal split validation on the historical period.}
\item{...}{Reserved; must be empty.}}
\value{An \code{acr_bias_adjust} object: \code{adjusted}, \code{signal},
optional \code{validation}, \code{settings}, \code{diagnostics},
\code{provenance}.}
\seealso{\code{\link{climaterisk_scenario}}}
\references{Cannon, A. J., Sobie, S. R. & Murdock, T. Q. (2015). Bias
correction of GCM precipitation by quantile mapping. \emph{J. Climate}
28:6938-6959. Michelangeli, P.-A., Vrac, M. & Loukos, H. (2009).
Probabilistic downscaling approaches. \emph{Geophys. Res. Lett.} 36:L11708.}
\examples{
# Extended examples: inst/examples/climaterisk_bias_adjust.R
set.seed(7)
obs <- rnorm(2000, 30, 2)
mod_h <- rnorm(2000, 28, 2.4)
mod_f <- rnorm(2000, 31, 2.8)
fit <- climaterisk_bias_adjust(obs, mod_h, mod_f, method = "qdm")
fit$signal
}
