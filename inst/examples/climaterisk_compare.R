library(agriClimateRisk)
w0 <- utils::read.csv(system.file("extdata","acr_demo_tropical.csv",package="agriClimateRisk"))
w <- climaterisk_weather(w0, station="station", lon="lon", lat="lat",
  variables=c(tmin="tmin",tmax="tmax",precip="precip"),
  units=c(tmin="degC",tmax="degC",precip="mm"))
make_demo_crop <- function(cultivar, ends, max_days) climaterisk_crop("maize",cultivar,
  stages=data.frame(stage_id=c("emergence","vegetative","flowering","grain_fill","maturity"),thermal_end=ends),
  thermal=list(tbase=10,tupper=30),metadata=list(max_cycle_days=max_days),source="synthetic teaching profile")
early <- make_demo_crop("early_demo",c(50,150,200,250,300),120)
late <- make_demo_crop("late_demo",c(60,180,260,360,500),160)

# Example 1: compare cycle-completion probabilities of two cultivars
ce <- climaterisk_completion(w,early,c("02-01","03-01"),deadline=120)
cl <- climaterisk_completion(w,late,c("02-01","03-01"),deadline=120)
cmp1 <- climaterisk_compare(ce,cl,metric="completion",labels=c("early","late"))

# Example 2: compare sowing windows under the same heat rule
heat <- climaterisk_hazard("flowering heat","heat",threshold=34,duration=2,vulnerability=list(flowering=1),hazard_id="heat_flowering")
se <- climaterisk_sowing(w,early,list(heat),c("01-15","02-01","02-15","03-01"),deadline=120)
sl <- climaterisk_sowing(w,late,list(heat),c("01-15","02-01","02-15","03-01"),deadline=160)
cmp2 <- climaterisk_compare(se,sl,metric="window",labels=c("early","late"),rank="pareto")

# Example 3: compare hazard probabilities while auditing identical hazard definitions
cmp3 <- climaterisk_compare(se,sl,metric="risk",labels=c("early","late"),align="intersection")
