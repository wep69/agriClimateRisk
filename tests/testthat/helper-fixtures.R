fixture_weather <- function(n = 10L) {
  i <- seq_len(n) - 1L
  d <- data.frame(
    date = as.Date("2026-01-01") + i,
    station = "A",
    tmin = 10 + (i %% 10),
    tmax = 30 + (i %% 10),
    precip = rep(c(0,0,5,0,12,0,0,1,0,0), length.out=n)
  )
  climaterisk_weather(d, station="station",
    variables=c(tmin="tmin", tmax="tmax", precip="precip"),
    units=c(tmin="degC", tmax="degC", precip="mm"))
}
fixture_crop <- function() {
  climaterisk_crop("maize", "demo", stages=data.frame(
    stage_id=c("emergence","vegetative","flowering","maturity"),
    thermal_end=c(50,150,250,400)), thermal=list(tbase=10,tupper=35), source="test fixture")
}

fixture_decision_weather <- function(years = 2020:2022, heat_window = TRUE) {
  dates <- seq(as.Date(paste0(min(years),"-01-01")), as.Date(paste0(max(years),"-12-31")), by="day")
  tmin <- rep(10, length(dates)); tmax <- rep(30, length(dates))
  if (isTRUE(heat_window)) {
    md <- format(dates, "%m-%d")
    tmax[md %in% c("02-17","02-18","02-19")] <- 38
  }
  d <- data.frame(date=dates, station="D", tmin=tmin, tmax=tmax, precip=0)
  climaterisk_weather(d, station="station",
    variables=c(tmin="tmin",tmax="tmax",precip="precip"),
    units=c(tmin="degC",tmax="degC",precip="mm"))
}

fixture_early_crop <- function() {
  climaterisk_crop("maize","early",
    stages=data.frame(stage_id=c("emergence","vegetative","flowering","maturity"),thermal_end=c(50,150,200,300)),
    thermal=list(tbase=10,tupper=30),metadata=list(max_cycle_days=60),source="test fixture")
}

fixture_late_crop <- function() {
  climaterisk_crop("maize","late",
    stages=data.frame(stage_id=c("emergence","vegetative","flowering","maturity"),thermal_end=c(100,300,500,700)),
    thermal=list(tbase=10,tupper=30),metadata=list(max_cycle_days=100),source="test fixture")
}


fixture_event_object <- function(id, starts, ends, occurred_years=seq_along(starts)+2019L) {
  h <- climaterisk_hazard(id,"heat",hazard_id=id,threshold=35,duration=1)
  years <- 2020:2024
  exposure <- tibble::tibble(.site_id="A",year=years,sowing_id=NA_character_,sowing_date=as.Date(NA),stage_id=NA_character_,exposure_start=as.Date(paste0(years,"-01-01")),exposure_end=as.Date(paste0(years,"-12-31")),expected_steps=365L,n_steps=365L,n_valid=365L,complete_dates=TRUE,valid_exposure=TRUE)
  events <- tibble::tibble(event_id=paste0(id,"_",seq_along(starts)),hazard_id=id,hazard_type="heat",.site_id="A",year=occurred_years,sowing_id=NA_character_,sowing_date=as.Date(NA),stage_id=NA_character_,event_start=as.Date(starts),event_end=as.Date(ends),duration=as.integer(as.Date(ends)-as.Date(starts))+1L,peak=40,severity=1,threshold=35,variable="tmax",direction="above")
  structure(list(events=events,exposure=exposure,hazard=h,provenance=list(input_hash="fixture")),class=c("acr_event","agriClimateRisk_result"))
}

fixture_scenario_pair <- function(warm = 0, members = 2L) {
  bdates <- seq(as.Date("2001-01-01"), as.Date("2003-12-31"), by="day")
  fdates <- seq(as.Date("2041-01-01"), as.Date("2043-12-31"), by="day")
  make <- function(dates, add = 0, station = "S") {
    data.frame(date=dates, station=station, tmin=rep(15+add,length(dates)) + rep(c(0,0.2,0.4,0.1), length.out=length(dates)), tmax=rep(30+add,length(dates)) + rep(c(0,0.3,0.6,0.2), length.out=length(dates)), precip=rep(c(0,0,5,0,0,10,0), length.out=length(dates)))
  }
  ref <- climaterisk_weather(make(bdates), station="station", variables=c(tmin="tmin",tmax="tmax",precip="precip"), units=c(tmin="degC",tmax="degC",precip="mm"))
  out <- list()
  for (i in seq_len(members)) {
    hist <- make(bdates, add=0.5*i)
    fut <- make(fdates, add=warm+0.2*i)
    d <- rbind(hist, fut)
    out[[paste0("M",i)]] <- climaterisk_weather(d, station="station", variables=c(tmin="tmin",tmax="tmax",precip="precip"), units=c(tmin="degC",tmax="degC",precip="mm"), source=paste0("fixture_M",i))
  }
  md <- data.frame(label=names(out), gcm=rep(c("GCM_A","GCM_B"),length.out=members), member=paste0("r",seq_len(members)), ssp="SSP2-4.5")
  list(reference=ref, future=out, metadata=md)
}

fixture_scenario_crop <- function() {
  climaterisk_crop("maize","scenario_demo",
    stages=data.frame(stage_id=c("emergence","flowering","maturity"), thermal_end=c(50,180,300)),
    thermal=list(tbase=10,tupper=40), source="scenario test fixture")
}

fixture_scenario_heat <- function() {
  climaterisk_hazard("flowering heat","heat",hazard_id="heat35",variable="tmax",threshold=35,duration=2,
    vulnerability=list(flowering=1), reference="scenario test fixture")
}
