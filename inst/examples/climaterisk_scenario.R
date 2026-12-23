library(agriClimateRisk)
# Synthetic CMIP-like teaching fixture; labels are not real
# CMIP6 output and results are not a climate projection.
d <- read.csv(system.file("extdata", "acr_demo_cmip.csv",
                          package = "agriClimateRisk"))
mk <- function(x) climaterisk_weather(
  x, station = "station", lon = "lon", lat = "lat",
  variables = c(tmin = "tmin", tmax = "tmax",
                precip = "precip"),
  units = c(tmin = "degC", tmax = "degC", precip = "mm"))
ref <- mk(d[d$role == "reference", ])
labs <- unique(d$label[d$role != "reference"])
fut <- lapply(labs, function(l) mk(d[d$label == l, ]))
names(fut) <- labs
md <- unique(d[d$role != "reference",
               c("label", "gcm", "member", "ssp")])
crop <- climaterisk_crop(
  "maize", "demo",
  stages = data.frame(
    stage_id = c("emergence", "flowering", "maturity"),
    thermal_end = c(50, 180, 300)),
  thermal = list(tbase = 10, tupper = 40),
  source = "synthetic teaching")
heat <- climaterisk_hazard("flowering heat", "heat",
                           hazard_id = "heat30", threshold = 30,
                           duration = 2,
                           vulnerability = list(flowering = 1))

# Example 1: fixed-date flowering heat risk, no bias adjustment.
sc1 <- climaterisk_scenario(
  ref, fut, crop, list(heat),
  baseline_period = c("1991-01-01", "1995-12-31"),
  future_period = c("2041-01-01", "2045-12-31"),
  scenario_metadata = list(scenario_id = "demo", members = md),
  sowing_date = "02-01")
print(sc1$change)
print(sc1$ensemble_agreement)

# Example 2: sowing-window shift across members.
sc2 <- climaterisk_scenario(
  ref, fut, crop, list(heat),
  baseline_period = c("1991-01-01", "1995-12-31"),
  future_period = c("2041-01-01", "2045-12-31"),
  scenario_metadata = list(scenario_id = "demo_win",
                           members = md),
  sowing_dates = c("01-15", "02-01", "02-15"),
  completion_min = 0.5)
print(sc2$window_change)

# Example 3: decompose member change by GCM (corrected fraction
# with jackknife SE; the SE is a scale, not Wald calibration).
u <- climaterisk_uncertainty(sc1, method = "decompose",
                             sources = "gcm")
print(u$summary)
