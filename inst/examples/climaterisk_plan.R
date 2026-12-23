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

# Example 1: tropical maize thermal-time plan
p1 <- climaterisk_plan(make_weather("acr_demo_tropical.csv"), maize_demo(), sowing_dates="02-01", seed=101)

# Example 2: cool-season wheat plan using the frost fixture
p2 <- climaterisk_plan(make_weather("acr_demo_frost.csv"), wheat_demo(), sowing_dates="05-15")

# Example 3: common-bean plan for selected candidate dates
p3 <- climaterisk_plan(make_weather("acr_demo_tropical.csv"), bean_demo(), sowing_dates=c("02-01","03-01"), backend="native")
