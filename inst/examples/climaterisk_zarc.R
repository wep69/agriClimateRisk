library(agriClimateRisk)
# Example 1: inspect the offline schema-compatible teaching fixture
z1 <- climaterisk_zarc(
  source="bundled", crop="MILHO_DEMO", uf="PB",
  municipality="MUNICIPIO_DEMO", soil_class="AD4",
  cycle_group="Grupo I", season="2026/2027"
)

# Example 2: read the same schema from an explicitly supplied local CSV
fp <- system.file("extdata", "acr_demo_zarc.csv", package="agriClimateRisk")
z2 <- climaterisk_zarc(
  source="file", path=fp, crop="SOJA_DEMO", uf="GO", season="2026/2027"
)

# Example 3: compare package sowing feasibility with ZARC-style decendio inclusion
# The bundled row is synthetic and is not an official recommendation.
w0 <- utils::read.csv(system.file("extdata","acr_demo_semiarid.csv",package="agriClimateRisk"))
w <- climaterisk_weather(w0, station="station", lon="lon", lat="lat",
  variables=c(tmin="tmin",tmax="tmax",precip="precip",rh="rh",wind="wind",radiation="radiation"),
  units=c(tmin="degC",tmax="degC",precip="mm",rh="%",wind="m/s",radiation="MJ/m2/day"))
crop <- climaterisk_crop("maize","demo",
  stages=data.frame(stage_id=c("emergence","vegetative","flowering","maturity"),
                    thermal_end=c(50,150,200,300)),
  thermal=list(tbase=10,tupper=30), source="synthetic teaching profile")
heat <- climaterisk_hazard("flowering heat","heat",threshold=36,duration=2,
  vulnerability=list(flowering=1),hazard_id="heat_flowering")
sw <- climaterisk_sowing(w,crop,list(heat),c("10-05","11-05","05-05"),deadline=120)
z3 <- climaterisk_zarc(
  source="bundled", crop="MILHO_DEMO", uf="PB",
  municipality="MUNICIPIO_DEMO", soil_class="AD4",
  cycle_group="Grupo I", season="2026/2027", compare=sw
)
