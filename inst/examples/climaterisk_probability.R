library(agriClimateRisk)
w0 <- utils::read.csv(system.file("extdata","acr_demo_semiarid.csv",package="agriClimateRisk"))
w <- climaterisk_weather(w0,station="station",variables=c(tmin="tmin",tmax="tmax",precip="precip"),units=c(tmin="degC",tmax="degC",precip="mm"))
e <- climaterisk_extremes(w,climaterisk_hazard("heat","heat",threshold=36,duration=3))
# Example 1: empirical historical probability
p1 <- climaterisk_probability(e,method="empirical",min_n=1)
# Example 2: Wilson interval
p2 <- climaterisk_probability(e,method="wilson",min_n=1)
# Example 3: beta interval with uniform prior
p3 <- climaterisk_probability(e,method="beta",min_n=1)
