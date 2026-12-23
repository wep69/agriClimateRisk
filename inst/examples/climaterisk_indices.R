library(agriClimateRisk)
read_demo <- function(name) {
  read.csv(system.file("extdata", name, package = "agriClimateRisk"))
}
make_weather <- function(file, station = "station") {
  d <- read_demo(file)
  climaterisk_weather(d, station = station,
    lon = if ("lon" %in% names(d)) "lon" else NULL,
    lat = if ("lat" %in% names(d)) "lat" else NULL,
    variables = c(tmin="tmin", tmax="tmax", precip="precip"),
    units = c(tmin="degC", tmax="degC", precip="mm"),
    source = paste("deterministic fixture", file))
}
maize_demo <- function() climaterisk_crop(
  "maize", "early-demo",
  stages=data.frame(stage_id=c("emergence","vegetative","flowering","grain_fill","maturity"), thermal_end=c(90,650,800,1250,1550)),
  thermal=list(tbase=10,tupper=35), source="demonstration parameters only")
bean_demo <- function() climaterisk_crop(
  "common bean", "short-cycle-demo",
  stages=data.frame(stage_id=c("emergence","vegetative","flowering","pod_fill","maturity"), thermal_end=c(70,400,560,820,1050)),
  thermal=list(tbase=10,tupper=32), source="demonstration parameters only")
wheat_demo <- function() climaterisk_crop(
  "wheat", "cool-season-demo",
  stages=data.frame(stage_id=c("emergence","tillering","heading","grain_fill","maturity"), thermal_end=c(80,450,800,1150,1450)),
  thermal=list(tbase=0,tupper=30), source="demonstration parameters only")

w <- make_weather("acr_demo_tropical.csv")

# Example 1: cultivar-aware annual GDD
idx1 <- climaterisk_indices(w, "gdd", crop=maize_demo(), by="year")

# Example 2: annual precipitation totals
idx2 <- climaterisk_indices(w, "precip_total", by="year", na_policy="omit")

# Example 3: rainy-day counts using a 5-mm threshold
idx3 <- climaterisk_indices(w, "rain_days", by="year", method=list(rain_days=list(threshold=5)), na_policy="omit")
