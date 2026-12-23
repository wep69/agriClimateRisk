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

# Example 1: non-destructive QC of tropical weather
w <- make_weather("acr_demo_tropical.csv")
q1 <- climaterisk_qc(w)

# Example 2: explicit short-gap linear repair
w2 <- w
w2$data$tmin[50] <- NA_real_
q2 <- climaterisk_qc(w2, action="repair", impute="linear", max_gap=1)

# Example 3: physical-bound flagging after an intentionally corrupted test value
w3 <- w
w3$data$tmax[20] <- 90
q3 <- climaterisk_qc(w3, checks=c("bounds","consistency"))
