\name{climaterisk_partition}
\alias{climaterisk_partition}
\title{Hawkins-Sutton partition of ensemble variance by period}
\description{Partitions ensemble variance into scenario, model,
scenario-by-model interaction and internal (member) components per period, by
balanced two-way method of moments. Negative components are reported negative
with \code{status="negative_component_not_truncated"}, never truncated in
silence; fractions can then lie outside [0,1]. If the sum of components is
not positive (degenerate design, e.g. a pure interaction checkerboard with no
member noise), fractions are undefined: \code{NA} with
\code{status="fraction_undefined_nonpositive_component_sum"} (appended to any
component status) and a warning -- never \code{NA} fractions under an
\code{"ok"} status, and never invented shares. Unbalanced designs error with
cell counts instead of silent reweighting. A single-level factor yields NA
with declared status, not zero. Fractions are shares of ensemble spread, not
probabilities or causal attribution.}
\usage{
climaterisk_partition(data, value = "value", period = "period",
  model = "model", scenario = "scenario", member = "member", ...)
}
\arguments{
\item{data}{Long data frame, one row per ensemble member.}
\item{value, period, model, scenario, member}{Column names.}
\item{...}{Reserved; must be empty.}}
\value{An \code{acr_partition} object: \code{components} (period x component:
variance component, fraction, status), \code{settings}, \code{diagnostics},
\code{provenance}.}
\seealso{\code{\link{climaterisk_storylines}},
\code{\link{climaterisk_scenario}}, \code{\link{climaterisk_uncertainty}}}
\references{Hawkins, E. & Sutton, R. (2009). The potential to narrow
uncertainty in regional climate predictions. \emph{BAMS} 90:1095-1107.}
\examples{
# Extended examples: inst/examples/climaterisk_partition.R
set.seed(5)
grid <- expand.grid(period = c("2030s", "2050s"),
                    scenario = c("ssp245", "ssp585"),
                    model = paste0("GCM", 1:4), member = 1:3)
grid$value <- with(grid, 0.2 + 0.05 * (scenario == "ssp585") +
  0.08 * (period == "2050s") + rnorm(nrow(grid), 0, 0.03))
fit <- climaterisk_partition(grid)
fit$components
}
