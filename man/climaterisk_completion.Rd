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
\item{deadline}{Optional Date, \code{MM-DD}, or positive days after sowing. If NULL, a crop maximum-cycle setting or a recorded 365-day fallback is used.}
\item{fatal_hazards}{Optional list of \code{AcrHazard} objects treated as terminal failures when an event is observed before the deadline.}
\item{by}{Replicate dimension. Version 0.3.0 implements historical year.}
\item{conf}{Interval level.}
\item{interval}{Wilson or beta interval.}
\item{...}{Reserved documented stage/event options.}
}
\value{An \code{acr_completion} object containing replicate outcomes, completion probabilities, maturity timing, failure reasons, crop metadata, and provenance.}
\description{Evaluates whether a crop reaches thermal maturity before a deadline. Weather ending before an unresolved deadline is treated as censoring rather than automatic crop failure.}
