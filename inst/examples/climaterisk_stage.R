library(agriClimateRisk)
read_demo <- function(name) read.csv(system.file("extdata", name, package="agriClimateRisk"), check.names=FALSE)
make_weather <- function() {
  d <- read_demo("acr_demo_tropical.csv")
  climaterisk_weather(d, station="station", lon="lon", lat="lat",
    variables=c(tmin="tmin",tmax="tmax",precip="precip"),
    units=c(tmin="degC",tmax="degC",precip="mm"), source="deterministic fixture")
}
crop4 <- function() climaterisk_crop("demo crop","adapter-demo",
  stages=data.frame(stage_id=c("emergence","vegetative","flowering","maturity"),thermal_end=c(100,400,700,1000)),
  thermal=list(tbase=10,tupper=35), source="demonstration parameters only")
w <- make_weather(); crop <- crop4()

# Example 1: native thermal-time phenology remains available
ph1 <- climaterisk_stage(w, crop, as.Date("2022-02-01"), method="thermal_time")

# Example 2: import an already-generated Rwofost-like DVS table
rw <- read_demo("acr_demo_rwofost_output.csv")
rw$date <- as.Date(rw$date) + (as.Date("2022-02-01") - as.Date("2026-01-01"))
sm <- data.frame(stage_id=c("emergence","vegetative","flowering","maturity"),
  development_min=c(0,.3,.9,1.4), development_max=c(.3,.9,1.4,2.1))
ph2 <- climaterisk_stage(w, crop, as.Date("2022-02-01"), method="external",
  external=list(model="rwofost",data=rw,stage_map=sm,source="synthetic Rwofost schema fixture"), return_daily=TRUE)

# Example 3: import an APSIM report table with explicit stage-name mapping
ap <- read_demo("acr_demo_apsim_output.csv")
ap[["Clock.Today"]] <- as.Date(ap[["Clock.Today"]]) + (as.Date("2022-03-01") - as.Date("2026-01-01"))
map <- c(Emerging="emergence",Vegetative="vegetative",EarlyFlowering="flowering",Maturing="maturity")
ph3 <- climaterisk_stage(w, crop, as.Date("2022-03-01"), method="external",
  external=list(model="apsim",data=ap,stage_map=map,source="synthetic APSIM schema fixture"), return_daily=TRUE)
