\name{climaterisk_storylines}
\alias{climaterisk_storylines}
\title{Storyline-conditional ensemble summaries (no probability attached)}
\description{Summarises ensemble values within each declared storyline as
conditional descriptive statistics (n, median/mean, within-storyline
dispersion quantiles). No probability is attributed to any storyline: the
output carries no probability column at all (decision recorded in the Fase 3
post-verification, 1.2.0.9002: the earlier all-\code{NA}
\code{probability_attributed} marker column was removed so the output is
literally without a probability column), carries
\code{mode="storyline_conditional_no_probability"} on every row, and input
carrying a \code{probability}/\code{weight} column errors, so storyline output
cannot be silently mixed with the probabilistic ensemble view.}
\usage{
climaterisk_storylines(data, storyline = "storyline", value = "value",
  period = "period", quantiles = c(0.10, 0.90), ...)
}
\arguments{
\item{data}{Long data frame, one row per ensemble member.}
\item{storyline, value, period}{Column names; \code{period=NULL} for one
period.}
\item{quantiles}{Within-storyline dispersion quantiles.}
\item{...}{Reserved; must be empty.}}
\value{An \code{acr_storylines} object: \code{summary}, \code{settings},
\code{diagnostics}, \code{provenance}.}
\seealso{\code{\link{climaterisk_partition}},
\code{\link{climaterisk_scenario}}}
\references{Shepherd, T. G. et al. (2018). Storylines: an alternative
approach to representing uncertainty in physical aspects of climate change.
\emph{Climatic Change} 151:555-571.}
\examples{
# Extended examples: inst/examples/climaterisk_storylines.R
set.seed(6)
d <- data.frame(storyline = rep(c("hot_dry", "warm_wet"), each = 12),
                period = "2050s",
                value = c(rnorm(12, 0.45, 0.05), rnorm(12, 0.25, 0.04)))
fit <- climaterisk_storylines(d)
fit$summary
}
