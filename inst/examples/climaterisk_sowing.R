library(agriClimateRisk)
w0 <- utils::read.csv(system.file("extdata","acr_demo_semiarid.csv",package="agriClimateRisk"))
w <- climaterisk_weather(w0, station="station", lon="lon", lat="lat",
  variables=c(tmin="tmin",tmax="tmax",precip="precip",rh="rh",wind="wind",radiation="radiation"),
  units=c(tmin="degC",tmax="degC",precip="mm",rh="%",wind="m/s",radiation="MJ/m2/day"))
maize <- climaterisk_crop("maize","early_demo",
  stages=data.frame(stage_id=c("emergence","vegetative","flowering","grain_fill","maturity"),thermal_end=c(50,150,200,250,300)),
  thermal=list(tbase=10,tupper=30), source="synthetic teaching profile")
heat <- climaterisk_hazard("flowering heat","heat",threshold=36,duration=2,
  vulnerability=list(flowering=1),hazard_id="heat_flowering")
dry <- climaterisk_hazard("vegetative dry spell","dry_spell",threshold=1,duration=7,
  vulnerability=list(vegetative=1),hazard_id="dry_vegetative")
dates <- c("01-15","02-01","02-15","03-01")

# Example 1: Pareto window using completion and two hazards
s1 <- climaterisk_sowing(w, maize, list(heat,dry), dates, completion_min=0.75, deadline=120)

# Example 2: explicit hard risk constraint, without an arbitrary combined score
s2 <- climaterisk_sowing(w, maize, list(heat,dry), dates,
  constraints=data.frame(metric="risk_heat_flowering",operator="<=",value=0.25),
  completion_min=0.75, deadline=120)

# Example 3: weighted utility is created only because weights are explicit
s3 <- climaterisk_sowing(w, maize, list(heat,dry), dates, deadline=120,
  weights=c(completion_probability=0.5,risk_heat_flowering=0.3,risk_dry_vegetative=0.2))
