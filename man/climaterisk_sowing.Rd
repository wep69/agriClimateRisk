\name{climaterisk_sowing}
\alias{climaterisk_sowing}
\title{Evaluate probabilistic crop sowing windows}
\usage{climaterisk_sowing(x, crop = NULL, hazards = NULL,
 sowing_dates = NULL, constraints = NULL, objectives = NULL,
 completion_min = NULL, pareto = TRUE, weights = NULL,
 uncertainty = NULL, backend = "auto", ...)}
\arguments{
\item{x}{An \code{acr_weather} object or an \code{AcrPlan}.}
\item{crop}{An \code{AcrCrop}; may be inherited from a plan.}
\item{hazards}{List of \code{AcrHazard} definitions; may be inherited from a plan.}
\item{sowing_dates}{At least two candidate sowing dates or \code{MM-DD} strings.}
\item{constraints}{Explicit hard constraints as metric/operator/value rules.}
\item{objectives}{Objective directions as \code{minimize} or \code{maximize}. By default completion is maximized and each hazard probability is minimized.}
\item{completion_min}{Optional explicit lower bound for completion probability.}
\item{pareto}{Whether to identify Pareto-efficient feasible dates.}
\item{weights}{Optional explicit named objective weights. No weighted utility is calculated when NULL.}
\item{uncertainty}{Optional uncertainty specification stored for a later explicit uncertainty call.}
\item{backend}{Backend routing policy; auto/native in 0.7.0.}
\item{...}{Optional deadline, fatal hazards, or water-balance inputs described in the function documentation.}
}
\value{An \code{acr_sowing} object containing candidate metrics, hazard risk matrix, completion results, constraints, evaluability and feasibility flags, Pareto status, optional explicit weighted utility among feasible candidates, and window summaries that separate evaluable coverage from feasibility.}
\description{Evaluates candidate sowing dates without collapsing risk into an undocumented score. Hard constraints are applied first, then Pareto dominance; weighted utility is optional and requires user-supplied weights.}
