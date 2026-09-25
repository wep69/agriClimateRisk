\name{climaterisk_plan}
\alias{climaterisk_plan}
\title{Define an auditable agriClimateRisk analysis plan}
\usage{climaterisk_plan(weather, crop = NULL, hazards = list(), sowing_dates = NULL,
 locations = NULL, years_members = NULL, scenario = NULL, uncertainty = NULL,
 backend = "auto", seed = NULL, strict = TRUE, metadata = list())}
\arguments{
\item{weather}{An \code{acr_weather}.}
\item{crop}{Optional \code{AcrCrop}.}
\item{hazards}{List of \code{AcrHazard} objects.}
\item{sowing_dates}{Optional candidate dates.}
\item{locations}{Optional locations.}
\item{years_members}{Optional years/members.}
\item{scenario}{Optional \code{AcrScenarioSpec} describing a climate-scenario analysis.}
\item{uncertainty}{Optional uncertainty specification.}
\item{backend}{Backend policy: \code{auto}, \code{native}, \code{qmap}, or \code{xsdba}.}
\item{seed}{Optional seed.}
\item{strict}{Strict validation.}
\item{metadata}{Additional metadata.}
}
\value{An S7 \code{AcrPlan}.}
\description{Stores the immutable specification for a reproducible analysis.}

\details{Version 1.0.0 freezes and computes the plan hash from the complete crop, hazard, sowing, scenario, uncertainty, backend, strictness, and seed semantics rather than only a subset of hazard fields. This hash is used by the workflow cache to invalidate scientifically changed plans.}
