\name{climaterisk_probability}
\alias{climaterisk_probability}
\title{Estimate historical agroclimatic event probability}
\usage{climaterisk_probability(x, group_by = c("hazard_id", "stage_id", ".site_id"),
 occurrence = "event", method = c("empirical", "wilson", "beta"),
 conf = 0.95, weights = NULL, min_n = 10L, vulnerability = TRUE, ...)}
\arguments{
\item{x}{An \code{acr_event}.}
\item{group_by}{Grouping fields.}
\item{occurrence}{Occurrence definition.}
\item{method}{Probability/interval method.}
\item{conf}{Interval level.}
\item{weights}{Reserved; must be NULL in 0.7.0.}
\item{min_n}{Small-sample warning threshold.}
\item{vulnerability}{Retain vulnerability metadata.}
\item{...}{Reserved.}
}
\value{An \code{acr_risk} object.}
\description{Uses valid exposure periods as denominators; missing exposures are never treated as no-event years.}
