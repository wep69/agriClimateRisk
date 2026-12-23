library(agriClimateRisk)
w0 <- utils::read.csv(system.file("extdata","acr_demo_tropical.csv",package="agriClimateRisk"))
w <- climaterisk_weather(w0, station="station", lon="lon", lat="lat",
  variables=c(tmin="tmin",tmax="tmax",precip="precip"),
  units=c(tmin="degC",tmax="degC",precip="mm"))

# Example 1: early maize completion across three historical seasons
maize_early <- climaterisk_crop("maize","early_demo",
  stages=data.frame(stage_id=c("emergence","vegetative","flowering","grain_fill","maturity"),
    thermal_end=c(50,150,200,250,300)),
  thermal=list(tbase=10,tupper=30), metadata=list(max_cycle_days=120), source="synthetic teaching profile")
c1 <- climaterisk_completion(w, maize_early, c("02-01","03-01"), deadline=120)

# Example 2: contrast a later cultivar under the same weather and deadline
maize_late <- climaterisk_crop("maize","late_demo",
  stages=data.frame(stage_id=c("emergence","vegetative","flowering","grain_fill","maturity"),
    thermal_end=c(60,180,260,360,500)),
  thermal=list(tbase=10,tupper=30), metadata=list(max_cycle_days=160), source="synthetic teaching profile")
c2 <- climaterisk_completion(w, maize_late, c("02-01","03-01"), deadline=140)

# Example 3: a frost rule can be declared as a terminal failure mechanism
frost0 <- utils::read.csv(system.file("extdata","acr_demo_frost.csv",package="agriClimateRisk"))
wf <- climaterisk_weather(frost0, station="station", lon="lon", lat="lat",
  variables=c(tmin="tmin",tmax="tmax",precip="precip"),
  units=c(tmin="degC",tmax="degC",precip="mm"))
bean <- climaterisk_crop("common bean","demo",
  stages=data.frame(stage_id=c("emergence","vegetative","flowering","maturity"),thermal_end=c(40,120,180,300)),
  thermal=list(tbase=8,tupper=30), source="synthetic teaching profile")
frost <- climaterisk_hazard("terminal frost","frost",threshold=0,duration=1,hazard_id="terminal_frost")
c3 <- climaterisk_completion(wf, bean, c("05-01","06-01"), deadline=150, fatal_hazards=list(frost))
