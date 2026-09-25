\name{climaterisk_compare}
\alias{climaterisk_compare}
\title{Compare cultivar, sowing, completion, or risk results}
\usage{climaterisk_compare(..., metric = c("risk", "completion", "window",
 "scenario_change"), align = c("intersection", "union"),
 rank = c("none", "pareto"), conf = 0.95, labels = NULL)}
\arguments{
\item{...}{Two or more compatible \code{acr_completion}, \code{acr_sowing}, \code{acr_risk}, or \code{acr_scenario} objects.}
\item{metric}{Completion, risk, sowing-window, or scenario-change target. For \code{acr_scenario}, scenario change uses the ensemble mean delta while preserving member-level results in the source objects.}
\item{align}{Intersection of common strata or union retaining unmatched strata in descriptive output.}
\item{rank}{Optional Pareto ranking for sowing-result comparisons.}
\item{conf}{Comparison metadata interval level; existing source intervals are preserved.}
\item{labels}{Optional unique labels for the compared objects.}
}
\value{An \code{acr_comparison} object with aligned results, descriptive contrasts, hazard and sowing-decision definition audits, preserved source uncertainty information, and optional ranking.}
\description{Aligns compatible result objects and audits hazard definitions before risk comparison. Window and Pareto comparisons additionally require matching sowing-date grids, hazards, objectives, and constraints. Descriptive differences are reported relative to the first object; paired inferential intervals are not invented when their design is unavailable.}
