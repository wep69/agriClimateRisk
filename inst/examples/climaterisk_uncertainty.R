library(agriClimateRisk)
# Synthetic teaching data only; not an agronomic recommendation.
w0 <- read.csv(system.file("extdata", "acr_demo_semiarid.csv",
                          package = "agriClimateRisk"))
w <- climaterisk_weather(
  w0, station = "station",
  variables = c(tmin = "tmin", tmax = "tmax", precip = "precip"),
  units = c(tmin = "degC", tmax = "degC", precip = "mm"))
heat_ev <- climaterisk_extremes(
  w, climaterisk_hazard("heat", "heat", threshold = 36,
                        duration = 3, hazard_id = "heat36"))
dry_ev <- climaterisk_extremes(
  w, climaterisk_hazard("dry spell", "dry_spell", threshold = 1,
                        duration = 7, hazard_id = "dry7"))
rain_ev <- climaterisk_extremes(
  w, climaterisk_hazard("heavy rain", "harvest_rain",
                        threshold = 15, duration = 1,
                        hazard_id = "rain15"))

risk <- climaterisk_probability(heat_ev, method = "wilson",
                                min_n = 1)

# Example 1: year-cluster bootstrap of the stage/hazard risk.
# The Wilson interval on the original counts is the reported
# interval; percentiles are diagnostics only.
u1 <- climaterisk_uncertainty(risk, method = "bootstrap",
                              R = 500, seed = 1)
print(u1$summary)

# Example 2: Monte Carlo propagation of a declared threshold
# assumption through an explicit recomputation function.
recalc <- function(parameters, object) {
  ev <- climaterisk_extremes(
    w, climaterisk_hazard("heat", "heat",
                          threshold = parameters[["thr"]],
                          duration = 3, hazard_id = "heat36"))
  r <- climaterisk_probability(ev, method = "wilson", min_n = 1)
  c(risk = r$probability$probability[1])
}
u2 <- climaterisk_uncertainty(
  risk, method = "monte_carlo", R = 200, seed = 2,
  distributions = list(thr = list(dist = "uniform", min = 35,
                                  max = 37)),
  recompute = recalc)
print(u2$summary)

# Example 3: ensemble dispersion across compatible member risks
# (between-member dispersion, never a confidence interval).
members <- lapply(c(-1, 0, 1), function(add) {
  w0m <- w0
  w0m$tmax <- w0m$tmax + add
  wm <- climaterisk_weather(
    w0m, station = "station",
    variables = c(tmin = "tmin", tmax = "tmax",
                  precip = "precip"),
    units = c(tmin = "degC", tmax = "degC", precip = "mm"))
  ev <- climaterisk_extremes(
    wm, climaterisk_hazard("heat", "heat", threshold = 36,
                           duration = 3, hazard_id = "heat36"))
  climaterisk_probability(ev, method = "wilson", min_n = 1)
})
names(members) <- c("m1", "m2", "m3")
u3 <- climaterisk_uncertainty(members, method = "ensemble")
print(u3$summary)
