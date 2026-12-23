\name{climaterisk_forecast}
\alias{climaterisk_forecast}
\title{Verify probabilistic agroclimatic event forecasts with hindcasts}
\usage{
climaterisk_forecast(
  forecast,
  observed,
  case = "case_id",
  member = "member",
  event = "occurred",
  observed_event = "observed",
  group_by = NULL,
  reference = c("leave_one_out_climatology", "climatology"),
  fair = TRUE,
  reliability_bins = 5L,
  roc_thresholds = NULL,
  decision_thresholds = seq(0, 1, by = 0.1),
  cost_loss = NULL,
  conf = 0.95,
  min_cases = 10L
)
}
\arguments{
\item{forecast}{A data frame with one row per ensemble member and verification case. The
member-level event must already represent the agroclimatic event of interest.}
\item{observed}{A data frame with one observed binary event outcome per verification
case and stratum.}
\item{case}{Name of the verification-case identifier column in both tables.}
\item{member}{Name of the ensemble-member identifier column in \code{forecast}.}
\item{event}{Name of the binary 0/1 or FALSE/TRUE member-event column in
\code{forecast}.}
\item{observed_event}{Name of the binary verifying-event column in \code{observed}.}
\item{group_by}{Common stratification columns. If \code{NULL}, common columns among
\code{hazard_id}, \code{stage_id}, \code{sowing_key}, and \code{lead} are detected.}
\item{reference}{Reference probability for Brier Skill Score. The default is
leave-one-out climatology, which excludes the verifying case from its own climatological
reference.}
\item{fair}{Apply the finite-ensemble fair Brier correction when at least two members
are available.}
\item{reliability_bins}{Number of fixed probability bins used in the reliability table.}
\item{roc_thresholds}{Optional probability thresholds for ROC diagnostics. Defaults to
the unique forecast probabilities plus 0 and 1.}
\item{decision_thresholds}{Probability thresholds for binary action diagnostics. Set to
\code{NULL} to skip.}
\item{cost_loss}{Optional list with numeric \code{cost} and \code{loss}. Economic value
is not calculated unless these are supplied explicitly.}
\item{conf}{Confidence level for Wilson intervals around observed frequencies in
reliability bins.}
\item{min_cases}{Minimum number of cases flagged as adequate for calibration diagnostics
and routine skill interpretation.}
}
\value{An \code{acr_forecast} object containing member-derived probabilities, Brier and
fair-Brier skill summaries, reliability tables, ROC/AUC diagnostics, calibration
intercept/slope diagnostics, and optional decision/economic-value tables.}
\description{Verifies probabilistic crop- and stage-aware agroclimatic event forecasts
using retrospective ensemble forecasts. The current version expects event definitions to
have
been established before verification. It does not retrieve seasonal forecasts, generate
meteorological hindcasts, or convert meteorological skill into agronomic value
automatically.}
\details{For a forecast probability p, binary observation o, and ensemble size m greater
than one, the fair Brier case score is (p-o)^2 - p(1-p)/(m-1). The default reference is
leave-one-out climatology. Reliability tables report forecast probability, observed
frequency, sharpness, and Wilson intervals. ROC/AUC evaluates discrimination, not
calibration. Calibration intercept and slope are diagnostic only; this function does not
recalibrate probabilities. Optional relative economic value assumes a binary protective
action with explicit action cost and event loss and should be interpreted only when that
decision model is scientifically appropriate.}
\references{
Brier, G. W. (1950). Verification of forecasts expressed in
terms of probability. Monthly Weather Review, 78(1), 1-3.

Hanley, J. A. and McNeil, B. J. (1982). The meaning and use
of the area under a receiver operating characteristic (ROC) curve.
Radiology, 143(1), 29-36.

Wilson, E. B. (1927). Probable inference, the law of
succession, and statistical inference. Journal of the American
Statistical Association, 22(158), 209-212.
}
\seealso{
\code{\link{climaterisk_probability}}, \code{\link{climaterisk_conformal}}

Extended executable examples are installed
in \file{inst/examples/climaterisk_forecast.R}.
}
\examples{
fc <- read.csv(system.file("extdata", "acr_demo_hindcast.csv",
                           package = "agriClimateRisk"))
obs <- read.csv(system.file("extdata",
                            "acr_demo_hindcast_obs.csv",
                            package = "agriClimateRisk"))
skill <- climaterisk_forecast(
  fc[fc$hazard_id == "heat35", ],
  obs[obs$hazard_id == "heat35", ],
  group_by = c("hazard_id", "stage_id", "sowing_key", "lead"))
summary(skill)
}
