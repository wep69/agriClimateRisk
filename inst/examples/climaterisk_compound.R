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

# Example 1: concurrent heat and dry spell in the same exposure.
# Joint probability is reported with its Wilson interval, the
# expected joint probability under independence and the
# conditional probability; phi is case co-occurrence.
cp1 <- climaterisk_compound(list(heat_ev, dry_ev),
                            relation = "concurrent")
print(cp1$joint_summary)
print(cp1$dependence)

# Example 2: dry spell followed by heavy rain within 10 days.
cp2 <- climaterisk_compound(list(dry_ev, rain_ev),
                            relation = "sequential", window = 10,
                            order = c("dry7", "rain15"))
print(cp2$joint_summary)

# Example 3: conditional relation (rain given a preceding dry
# spell exposure), with explicit denominator.
cp3 <- climaterisk_compound(list(dry_ev, rain_ev),
                            relation = "conditional", window = 10,
                            order = c("dry7", "rain15"))
print(cp3$joint_summary)
