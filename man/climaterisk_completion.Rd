\name{climaterisk_completion}
\alias{climaterisk_completion}
\title{Estimate probability of completing a crop cycle}
\usage{climaterisk_completion(x, crop, sowing_dates, deadline = NULL,
 fatal_hazards = NULL, by = c("year", "member"), conf = 0.95,
 interval = c("wilson", "beta"), ...)}
\arguments{
\item{x}{An \code{acr_weather} object.}
\item{crop}{An \code{AcrCrop} specification.}
\item{sowing_dates}{Candidate Date, ISO-date, or \code{MM-DD} sowing values.}
\item{deadline}{Optional Date, \code{MM-DD}, or positive days after sowing. If NULL, a
crop maximum-cycle setting or a recorded 365-day fallback is used.}
\item{fatal_hazards}{Optional list of \code{AcrHazard} objects treated as terminal
failures when an event is observed before the deadline.}
\item{by}{Replicate dimension. The current version implements historical year.}
\item{conf}{Interval level.}
\item{interval}{Wilson or beta interval.}
\item{...}{Reserved documented stage/event options.}
}
\value{An \code{acr_completion} object containing replicate outcomes, completion
probabilities, maturity timing, failure reasons, crop metadata, and provenance.}
\description{Evaluates whether a crop reaches thermal maturity before a deadline.
Weather ending before an unresolved deadline is treated as censoring rather than
automatic crop failure.}
\references{
McMaster, G. S. and Wilhelm, W. W. (1997). Growing degree-days:
one equation, two interpretations. Agricultural and Forest
Meteorology, 87(4), 291-300.

Wilson, E. B. (1927). Probable inference, the law of
succession, and statistical inference. Journal of the American
Statistical Association, 22(158), 209-212.
}
\seealso{
\code{\link{climaterisk_crop}}, \code{\link{climaterisk_sowing}},
\code{\link{climaterisk_compare}}

Extended executable examples are installed
in \file{inst/examples/climaterisk_completion.R}.
}
\examples{
w0 <- read.csv(system.file("extdata", "acr_demo_semiarid.csv",
                           package = "agriClimateRisk"))
w <- climaterisk_weather(
  w0, station = "station",
  variables = c(tmin = "tmin", tmax = "tmax", precip = "precip"),
  units = c(tmin = "degC", tmax = "degC", precip = "mm"))
crop <- climaterisk_crop(
  "maize", "demo",
  stages = data.frame(
    stage_id = c("emergence", "vegetative", "flowering",
                 "grain_fill", "maturity"),
    thermal_end = c(50, 150, 200, 250, 300)),
  thermal = list(tbase = 10, tupper = 30),
  metadata = list(max_cycle_days = 120),
  source = "synthetic teaching profile")
comp <- climaterisk_completion(w, crop, c("02-01", "03-01"),
                               deadline = 120)
summary(comp)
}
