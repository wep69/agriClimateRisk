library(agriClimateRisk)
w0 <- utils::read.csv(system.file("extdata","acr_demo_semiarid.csv",package="agriClimateRisk"))
w <- climaterisk_weather(w0,station="station",lon="lon",lat="lat",variables=c(tmin="tmin",tmax="tmax",precip="precip",rh="rh",wind="wind",radiation="radiation"),units=c(tmin="degC",tmax="degC",precip="mm",rh="%",wind="m/s",radiation="MJ/m2/day"))
# Example 1: heat waves
heat <- climaterisk_extremes(w,climaterisk_hazard("heat","heat",threshold=36,duration=3))
# Example 2: dry spells
dry <- climaterisk_extremes(w,climaterisk_hazard("dry spell","dry_spell",threshold=1,duration=7))
# Example 3: harvest-rain events
rain <- climaterisk_extremes(w,climaterisk_hazard("harvest rain","harvest_rain",threshold=15,duration=1))
