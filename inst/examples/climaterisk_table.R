library(agriClimateRisk)
# Interpretation layer (Fase 2): table + plot from the same stored result.
w0 <- utils::read.csv(system.file("extdata","acr_demo_semiarid.csv",package="agriClimateRisk"))
w <- climaterisk_weather(w0,station="station",variables=c(tmin="tmin",tmax="tmax",precip="precip"),units=c(tmin="degC",tmax="degC",precip="mm"))
e <- climaterisk_extremes(w,climaterisk_hazard("heat","heat",threshold=36,duration=3))
r <- climaterisk_probability(e,method="wilson",min_n=1)
# Declared threshold: reading rule is applied; without it, none is.
climaterisk_table(r, threshold=0.30)
climaterisk_table(r, threshold=0.30, language="pt-BR")
plot(r, threshold=0.30)
