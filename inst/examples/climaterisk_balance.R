library(agriClimateRisk)
w <- utils::read.csv(system.file("extdata","acr_demo_semiarid.csv",package="agriClimateRisk"))
w <- climaterisk_weather(w,station="station",lon="lon",lat="lat",variables=c(tmin="tmin",tmax="tmax",precip="precip",rh="rh",wind="wind",radiation="radiation"),units=c(tmin="degC",tmax="degC",precip="mm",rh="%",wind="m/s",radiation="MJ/m2/day"))
crop <- climaterisk_crop("maize","demo",stages=data.frame(stage_id=c("veg","flower","fill","maturity"),thermal_end=c(400,800,1200,1600)),thermal=list(tbase=10,tupper=35),water=list(kc=1.05,p=.5,root_depth_m=1),source="synthetic teaching")
soil <- list(theta_fc=.30,theta_wp=.15,elevation_m=600)
# Example 1: Hargreaves ET0
b1 <- climaterisk_balance(w,crop,soil,et0="hargreaves")
# Example 2: FAO-56 PM from complete synthetic weather
b2 <- climaterisk_balance(w,crop,soil,et0="fao56_pm")
# Example 3: supplied ET0 and irrigation scenario
b3 <- climaterisk_balance(w,crop,soil,et0="provided",et0_values=rep(4.5,nrow(w$data)),irrigation=2)
