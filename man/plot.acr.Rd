\name{plot.acr}
\alias{plot.acr}
\alias{plot.acr_risk}
\alias{plot.acr_completion}
\alias{plot.acr_sowing}
\alias{plot.acr_scenario}
\alias{plot.acr_uncertainty}
\alias{plot.acr_event}
\alias{plot.acr_compound}
\alias{plot.acr_forecast}
\alias{plot.acr_balance}
\alias{plot.acr_bayes}
\alias{plot.acr_extremes_trend}
\alias{plot.acr_pot}
\alias{plot.acr_dependence}
\alias{plot.acr_conformal}
\alias{plot.acr_partition}
\alias{plot.acr_storylines}
\alias{plot.acr_bias_adjust}
\title{Plot agriClimateRisk results}
\usage{
\method{plot}{acr_risk}(x, type = "forest", threshold = NULL, xlim = NULL, main = NULL,
...)
\method{plot}{acr_completion}(x, type = "forest", threshold = NULL, xlim = NULL, main =
NULL, ...)
\method{plot}{acr_sowing}(x, type = c("curve", "window"), threshold = NULL, ylim = NULL,
main = NULL, ...)
\method{plot}{acr_scenario}(x, type = c("ensemble", "fan"), threshold = NULL, main =
NULL, ...)
\method{plot}{acr_uncertainty}(x, type = NULL, threshold = NULL, xlim = NULL, main =
NULL, ...)
\method{plot}{acr_event}(x, type = NULL, threshold = NULL, main = NULL, ...)
\method{plot}{acr_compound}(x, type = "forest", threshold = NULL, xlim = NULL, main =
NULL, ...)
\method{plot}{acr_forecast}(x, type = c("reliability", "roc"), main = NULL, ...)
\method{plot}{acr_balance}(x, type = "trajectory", main = NULL, ...)
\method{plot}{acr_bayes}(x, type = "forest", threshold = NULL, xlim = NULL, main = NULL,
...)
\method{plot}{acr_extremes_trend}(x, type = "trend", main = NULL, ...)
\method{plot}{acr_pot}(x, type = c("stability", "return_level"), main = NULL, ...)
\method{plot}{acr_dependence}(x, type = c("pseudo", "joint"), main = NULL, ...)
\method{plot}{acr_conformal}(x, type = "coverage", main = NULL, ...)
\method{plot}{acr_partition}(x, type = "fractions", main = NULL, ...)
\method{plot}{acr_storylines}(x, type = "strip", main = NULL, ...)
\method{plot}{acr_bias_adjust}(x, type = "signal", main = NULL, ...)
}
\arguments{
\item{x}{Result object.}
\item{type}{Plot type per class: risk \code{"forest"} or \code{"heatmap"} (stage x year
event occurrence, fixed [0,1] colour scale, grey \code{NA} cell = no valid exposure,
never zero); completion/compound \code{"forest"}; sowing \code{"curve"} (risk by sowing
date x stage, small multiples by hazard) or \code{"window"}; scenario \code{"ensemble"}
(member strip of deltas, members matched by the full stratum key including
\code{hazard_id}) or \code{"fan"} (member trajectories over ordered sowing dates with
dispersion band; baseline subset to the plotted stratum, extra baseline rows warned);
uncertainty \code{"forest"}, \code{"strip"}, or \code{"decompose"} (fixed [-1,1]
fraction scale, clipped bars arrowed and declared, status never truncated); event
\code{"return_level"}, \code{"trajectory"}, or \code{"heatmap"}; forecast
\code{"reliability"} or \code{"roc"}; balance \code{"trajectory"}; Fase 3: bayes
\code{"forest"} (posterior HDI with shaded ROPE, never labelled a confidence interval),
extremes_trend \code{"trend"}, pot \code{"stability"}/\code{"return_level"}, dependence
\code{"pseudo"}/\code{"joint"}, conformal \code{"coverage"}, partition
\code{"fractions"}, storylines \code{"strip"} (no probability attributed), bias_adjust
\code{"signal"}.}
\item{threshold}{Optional declared decision threshold drawn as a dashed, labelled line.
Stored sowing constraints are used when \code{NULL}. On a probability scale a threshold
outside [0,1] errors; a threshold supplied for a type that draws none (heatmap,
trajectory, decompose, scenario deltas) errors instead of being silently ignored.}
\item{xlim, ylim}{Optional explicit axis limits; zooming a probability axis away from
[0,1] is annotated on the figure.}
\item{main}{Optional title override.}
\item{...}{Reserved; unknown arguments error.}
}
\value{Invisibly, a data frame with the plotted values.}
\description{Base-graphics plots (no new dependency) that always draw the stored
uncertainty, labelled by kind: confidence/credible interval, between-member dispersion
(not a confidence interval), or sensitivity dispersion/bounds. Probability axes are
fixed to [0,1] unless the user zooms (annotated); delta axes are symmetric around zero.
\code{NA} estimates are drawn as a grey x labelled \code{NA (not zero)}. Colour is the
colourblind-safe Okabe-Ito palette, always redundant with symbol/line type.}
\references{
Okabe, M. and Ito, K. (2008). Color universal design (CUD):
how to make figures and presentations that are friendly to
colorblind people. (Palette used redundantly with symbol/line type.)

Wilson, E. B. (1927). Probable inference, the law of
succession, and statistical inference. Journal of the American
Statistical Association, 22(158), 209-212.
}
\seealso{
\code{\link{climaterisk_table}}, \code{\link{climaterisk_probability}}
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
plot(r, threshold = 0.30)
}
