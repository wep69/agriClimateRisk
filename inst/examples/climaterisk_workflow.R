library(agriClimateRisk)
# Three agronomic examples for climaterisk_workflow().
# Bundled data and profile parameters are synthetic teaching fixtures.

w0 <- utils::read.csv(system.file("extdata", "acr_demo_semiarid.csv", package = "agriClimateRisk"))
w <- climaterisk_weather(
  w0, station = "station", lon = "lon", lat = "lat",
  variables = c(tmin = "tmin", tmax = "tmax", precip = "precip",
                rh = "rh", wind = "wind", radiation = "radiation"),
  units = c(tmin = "degC", tmax = "degC", precip = "mm",
            rh = "%", wind = "m/s", radiation = "MJ/m2/day")
)
maize <- climaterisk_crop(
  "maize", "workflow_demo",
  stages = data.frame(
    stage_id = c("emergence", "vegetative", "flowering", "maturity"),
    thermal_end = c(50, 150, 220, 320)
  ),
  thermal = list(tbase = 10, tupper = 30),
  metadata = list(max_cycle_days = 100),
  source = "synthetic teaching profile"
)
heat <- climaterisk_hazard(
  "flowering heat", "heat", hazard_id = "heat36",
  variable = "tmax", threshold = 36, duration = 2,
  vulnerability = list(flowering = 1)
)
dry <- climaterisk_hazard(
  "vegetative dry spell", "dry_spell", hazard_id = "dry7",
  variable = "precip", threshold = 1, direction = "at_or_below", duration = 7,
  vulnerability = list(vegetative = 1)
)

# Example 1: historical maize workflow with stage-aware heat and dry-spell risk
plan1 <- climaterisk_plan(
  w, maize, list(heat, dry),
  sowing_dates = c("01-15", "02-01", "02-15")
)
flow1 <- climaterisk_workflow(
  plan1, completion = TRUE, probability = TRUE
)
flow1$results$probability

# Example 2: candidate sowing dates with Pareto decision output
flow2 <- climaterisk_workflow(
  plan1,
  completion = TRUE,
  sowing = TRUE,
  sowing_args = list(completion_min = 0.70, deadline = 120),
  extremes = FALSE,
  probability = FALSE,
  stages = FALSE
)
flow2$results$sowing$window

# Example 3: identical analysis with a validated persistent cache
cache_dir <- file.path(tempdir(), "acr_workflow_cache")
flow3a <- climaterisk_workflow(
  plan1, stages = FALSE, indices = TRUE, extremes = FALSE,
  probability = FALSE, cache = TRUE, cache_dir = cache_dir
)
flow3b <- climaterisk_workflow(
  plan1, stages = FALSE, indices = TRUE, extremes = FALSE,
  probability = FALSE, cache = TRUE, cache_dir = cache_dir
)
flow3b$cache$hit
