test_that("Rwofost DVS adapter maps every crop stage", {
  d <- utils::read.csv(system.file("extdata","acr_demo_rwofost_output.csv",package="agriClimateRisk"),check.names=FALSE)
  d$date <- as.Date(d$date)
  w <- fixture_weather(n=40); w$data$.date <- as.Date("2026-01-01") + seq_len(nrow(w$data))-1L; w$time$start<-min(w$data$.date);w$time$end<-max(w$data$.date)
  crop <- climaterisk_crop("toy",stages=data.frame(stage_id=c("emergence","vegetative","flowering","maturity"),thermal_end=c(100,200,300,400)),thermal=list(tbase=10,tupper=35))
  sm <- data.frame(stage_id=c("emergence","vegetative","flowering","maturity"),development_min=c(0,.3,.9,1.4),development_max=c(.3,.9,1.4,2.1))
  ph <- climaterisk_stage(w,crop,as.Date("2026-01-01"),method="external",external=list(model="rwofost",data=d,stage_map=sm),return_daily=TRUE)
  expect_equal(ph$phenology_tier,"C_crop_model")
  expect_true(ph$completion$complete)
  expect_equal(unique(ph$stages$stage_id),crop@stages$stage_id)
  expect_true(all(c("lai","biomass","soil_moisture") %in% names(ph$daily)))
})

test_that("APSIM categorical stage adapter uses explicit map", {
  d <- utils::read.csv(system.file("extdata","acr_demo_apsim_output.csv",package="agriClimateRisk"),check.names=FALSE)
  w <- fixture_weather(n=40); crop <- climaterisk_crop("toy",stages=data.frame(stage_id=c("emergence","vegetative","flowering","maturity"),thermal_end=c(100,200,300,400)),thermal=list(tbase=10,tupper=35))
  map <- c(Emerging="emergence",Vegetative="vegetative",EarlyFlowering="flowering",Maturing="maturity")
  ph <- climaterisk_stage(w,crop,as.Date("2026-01-01"),method="external",external=list(model="apsim",data=d,stage_map=map))
  expect_true(ph$completion$complete)
  expect_equal(ph$diagnostics$model,"apsim")
})

test_that("DSSAT YEAR DOY plus GSTD can be imported without DSSAT package", {
  d <- utils::read.csv(system.file("extdata","acr_demo_dssat_output.csv",package="agriClimateRisk"),check.names=FALSE)
  w <- fixture_weather(n=40); crop <- climaterisk_crop("toy",stages=data.frame(stage_id=c("emergence","vegetative","flowering","maturity"),thermal_end=c(100,200,300,400)),thermal=list(tbase=10,tupper=35))
  sm <- data.frame(stage_id=c("emergence","vegetative","flowering","maturity"),development_min=c(.5,1.5,2.5,3.5),development_max=c(1.5,2.5,3.5,4.5))
  ph <- climaterisk_stage(w,crop,as.Date("2026-01-01"),method="external",external=list(model="dssat",data=d,stage_map=sm))
  expect_true(ph$completion$complete)
  expect_equal(ph$stages$stage_start[1],as.Date("2026-01-01"))
})

test_that("PCSE categorical output auto-normalizes matching stage names", {
  d <- utils::read.csv(system.file("extdata","acr_demo_pcse_output.csv",package="agriClimateRisk"),check.names=FALSE)
  w <- fixture_weather(n=40); crop <- climaterisk_crop("toy",stages=data.frame(stage_id=c("emerging","vegetative","reproductive","mature"),thermal_end=c(100,200,300,400)),thermal=list(tbase=10,tupper=35))
  ph <- climaterisk_stage(w,crop,as.Date("2026-01-01"),method="external",external=list(model="pcse",data=d),return_daily=TRUE)
  expect_true(ph$completion$complete)
  expect_true("development_index" %in% names(ph$daily))
})

test_that("AquaCrop growth_stage requires an explicit numeric mapping", {
  d <- utils::read.csv(system.file("extdata","acr_demo_aquacrop_output.csv",package="agriClimateRisk"),check.names=FALSE)
  w <- fixture_weather(n=40); crop <- climaterisk_crop("toy",stages=data.frame(stage_id=c("emergence","vegetative","flowering","maturity"),thermal_end=c(100,200,300,400)),thermal=list(tbase=10,tupper=35))
  expect_error(climaterisk_stage(w,crop,as.Date("2026-01-01"),method="external",external=list(model="aquacrop",data=d)))
  sm <- data.frame(stage_id=c("emergence","vegetative","flowering","maturity"),development_min=c(.5,1.5,2.5,3.5),development_max=c(1.5,2.5,3.5,4.5))
  ph <- climaterisk_stage(w,crop,as.Date("2026-01-01"),method="external",external=list(model="aquacrop",data=d,stage_map=sm),return_daily=TRUE)
  expect_true(ph$completion$complete)
  expect_true(all(c("canopy_cover","biomass","root_depth","water_stress") %in% names(ph$daily)))
})

test_that("external adapter rejects backward mapped stage progression", {
  d <- data.frame(date=as.Date("2026-01-01")+0:3,stage=c("a","b","a","c"))
  w <- fixture_weather(n=10); crop <- climaterisk_crop("toy",stages=data.frame(stage_id=c("a","b","c"),thermal_end=c(100,200,300)),thermal=list(tbase=10,tupper=35))
  expect_error(climaterisk_stage(w,crop,as.Date("2026-01-01"),method="external",external=list(model="canonical",data=d)))
})

test_that("native APSIM and DSSAT file readers are optional", {
  expect_true("cropmodel_external_table" %in% climaterisk_capabilities()$capabilities$feature)
  cap <- climaterisk_capabilities()$capabilities
  expect_true(all(c("cropmodel_apsim","cropmodel_dssat","cropmodel_pcse","cropmodel_aquacrop") %in% cap$feature))
})


test_that("external crop-model stages feed the standard stage-aware hazard engine", {
  d <- utils::read.csv(system.file("extdata","acr_demo_pcse_output.csv",package="agriClimateRisk"),check.names=FALSE)
  w <- fixture_weather(n=40)
  crop <- climaterisk_crop("toy",stages=data.frame(stage_id=c("emerging","vegetative","reproductive","mature"),thermal_end=c(100,200,300,400)),thermal=list(tbase=10,tupper=35))
  ph <- climaterisk_stage(w,crop,as.Date("2026-01-01"),method="external",external=list(model="pcse",data=d))
  hz <- climaterisk_hazard("heat","heat",hazard_id="heat35",variable="tmax",threshold=35,duration=1)
  ev <- climaterisk_extremes(w,hz,crop=crop,stages=ph)
  expect_s3_class(ev,"acr_event")
  expect_true(all(unique(ev$exposure$stage_id) %in% crop@stages$stage_id))
})
