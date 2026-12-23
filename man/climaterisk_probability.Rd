\name{climaterisk_probability}
\alias{climaterisk_probability}
\title{Estimate historical agroclimatic event probability}
\usage{climaterisk_probability(x, group_by = c("hazard_id", "stage_id", ".site_id"),
 occurrence = "event", method = c("wilson", "beta", "empirical"),
 conf = 0.95, weights = NULL, min_n = 10L, vulnerability = TRUE, ...)}
\arguments{
\item{x}{An \code{acr_event}.}
\item{group_by}{Grouping fields. Pooling distinct stages/sowing dates warns:
the estimand unit changes from years to pooled exposures.}
\item{occurrence}{Occurrence definition; only \code{"event"}.}
\item{method}{\code{"wilson"} (default), \code{"beta"} (Beta(1,1) credible
interval; \code{estimate} is the posterior mean), or \code{"empirical"}
(no interval, warns).}
\item{conf}{Interval level.}
\item{weights}{Reserved; must be NULL.}
\item{min_n}{Small-sample warning threshold.}
\item{vulnerability}{Retain vulnerability metadata.}
\item{...}{Must be empty.}
}
\value{An \code{acr_risk} object. The probability table includes \code{n},
\code{events}, \code{n_invalid}, \code{probability}, \code{estimate},
\code{se}, \code{mc_se} (NA: no Monte Carlo), interval,
\code{probability_min}/\code{probability_max} sensitivity bounds over
invalid exposures, and \code{status}. All-invalid groups are returned with
\code{n=0} and \code{status="no_valid_exposure"}, never silently dropped.}
\description{Uses valid exposure periods as denominators; missing or partial
exposures are never treated as no-event years. Wilson exact coverage at
nominal 95\% is 0.914-0.979 on the validated grid; k=0 never yields [0,0].}
\references{
Wilson, E. B. (1927). Probable inference, the law of
succession, and statistical inference. Journal of the American
Statistical Association, 22(158), 209-212.
}
\seealso{
\code{\link{climaterisk_extremes}}, \code{\link{climaterisk_uncertainty}},
\code{\link{climaterisk_bayes_risk}}, \code{\link{climaterisk_table}}

Extended executable examples are installed
in \file{inst/examples/climaterisk_probability.R}.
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
as.data.frame(r)
}
