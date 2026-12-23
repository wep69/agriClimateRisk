.acr_es <- function(t) 0.6108 * exp((17.27*t)/(t+237.3))
.acr_delta <- function(t) 4098 * .acr_es(t)/(t+237.3)^2
.acr_pressure <- function(z) 101.3 * ((293 - 0.0065*z)/293)^5.26

.acr_et0_hargreaves <- function(tmin, tmax, lat, date) {
  tmean <- (tmin+tmax)/2
  phi <- lat*pi/180
  j <- .acr_doy(date)
  dr <- 1 + 0.033*cos(2*pi*j/365)
  delta <- 0.409*sin(2*pi*j/365 - 1.39)
  ws <- acos(pmax(-1, pmin(1, -tan(phi)*tan(delta))))
  ra <- (24*60/pi)*0.0820*dr*(ws*sin(phi)*sin(delta) + cos(phi)*cos(delta)*sin(ws))
  pmax(0, 0.0023 * (tmean + 17.8) * sqrt(pmax(tmax-tmin, 0)) * ra)
}

.acr_ea_daily <- function(d) {
  es <- (.acr_es(d$tmin)+.acr_es(d$tmax))/2
  if ("ea" %in% names(d)) return(list(ea=d$ea, method="provided_actual_vapour_pressure"))
  if (all(c("rhmin","rhmax") %in% names(d))) {
    ea <- (.acr_es(d$tmin)*(d$rhmax/100) + .acr_es(d$tmax)*(d$rhmin/100))/2
    return(list(ea=ea, method="FAO56_RHmin_RHmax_Eq17"))
  }
  if ("rhmax" %in% names(d)) return(list(ea=.acr_es(d$tmin)*(d$rhmax/100), method="FAO56_RHmax_Eq18"))
  if ("rh" %in% names(d)) return(list(ea=es*(d$rh/100), method="FAO56_RHmean_Eq19_less_preferred"))
  .acr_abort("FAO-56 Penman-Monteith requires ea, RHmax/RHmin, RHmax, or RHmean information.")
}

.acr_wind_to_2m <- function(u, height_m) {
  if (!is.numeric(height_m) || length(height_m)!=1L || !is.finite(height_m) || height_m<=0.1) .acr_abort("wind_height_m must be one positive measurement height in metres.")
  if (abs(height_m-2)<sqrt(.Machine$double.eps)) return(u)
  u * 4.87/log(67.8*height_m-5.42)
}

.acr_et0_fao56 <- function(tmin,tmax,ea,wind,rs,lat,date,elevation=0) {
  tmean <- (tmin+tmax)/2
  es <- (.acr_es(tmin)+.acr_es(tmax))/2
  delta_s <- .acr_delta(tmean)
  gamma <- 0.000665*.acr_pressure(elevation)
  phi <- lat*pi/180; j <- .acr_doy(date)
  dr <- 1+0.033*cos(2*pi*j/365); soldec <- 0.409*sin(2*pi*j/365-1.39)
  ws <- acos(pmax(-1,pmin(1,-tan(phi)*tan(soldec))))
  ra <- (24*60/pi)*0.0820*dr*(ws*sin(phi)*sin(soldec)+cos(phi)*cos(soldec)*sin(ws))
  rso <- (0.75+2e-5*elevation)*ra
  rns <- (1-0.23)*rs
  sigma <- 4.903e-9
  rs_rso <- pmin(1, pmax(0.05, rs/pmax(rso,1e-6)))
  cloud <- pmax(0.05, 1.35*rs_rso-0.35)
  rnl <- sigma*((tmax+273.16)^4+(tmin+273.16)^4)/2 * (0.34-0.14*sqrt(pmax(ea,0))) * cloud
  rn <- rns-rnl
  num <- 0.408*delta_s*rn + gamma*(900/(tmean+273))*wind*(es-ea)
  den <- delta_s + gamma*(1+0.34*wind)
  pmax(0, num/den)
}

#' Compute a daily crop root-zone water balance
#'
#' Implements a transparent FAO-56-style depletion balance. Meteorological
#' dry spell and root-zone crop water stress remain separate concepts.
#'
#' @param x `acr_weather` object containing daily precipitation and the variables required by the selected ET0 method.
#' @param crop `AcrCrop` with `water` parameters. `water$kc` and `water$p` default to 1 and 0.5 when absent; root depth may be supplied by crop or soil.
#' @param soil Named list with `theta_fc`, `theta_wp`, and `root_depth_m` unless root depth is supplied by the crop.
#' @param method Water-balance method. The current version implements `fao56` and `bucket` as the same auditable depletion kernel; `backend` is reserved.
#' @param et0 ET0 method: FAO-56 Penman-Monteith, Hargreaves, or a provided series.
#' @param irrigation Numeric scalar/vector in mm day-1.
#' @param initial_depletion Initial root-zone depletion in mm.
#' @param runoff Numeric scalar/vector in mm day-1.
#' @param capillary_rise Numeric scalar/vector in mm day-1.
#' @param backend `native` in the current version. `pyfao56` is reserved for later cross-validation.
#' @param ... For `et0='provided'`, supply `et0_values`; for FAO-56 PM supply `elevation_m` when not stored in crop/soil metadata and optionally `wind_height_m` if wind is not already measured/standardized at 2 m.
#' @return An S3 `acr_balance` object containing the daily balance and closure diagnostics.
#' @export
#' @seealso [climaterisk_weather()], [climaterisk_crop()], [climaterisk_extremes()]
#'   Extended executable examples are installed in
#'   `inst/examples/climaterisk_balance.R`.
#' @references
#'
#'   Allen, R. G. et al. (1998). Crop evapotranspiration: guidelines
#'   for computing crop water requirements. FAO Irrigation and Drainage
#'   Paper 56. Food and Agriculture Organization of the United Nations.
#' @examples
#'
#' w0 <- read.csv(system.file("extdata", "acr_demo_semiarid.csv",
#'                            package = "agriClimateRisk"))
#' w <- climaterisk_weather(
#'   w0, station = "station", lon = "lon", lat = "lat",
#'   variables = c(tmin = "tmin", tmax = "tmax", precip = "precip",
#'                 rh = "rh", wind = "wind", radiation = "radiation"),
#'   units = c(tmin = "degC", tmax = "degC", precip = "mm", rh = "%",
#'             wind = "m/s", radiation = "MJ/m2/day"))
#' crop <- climaterisk_crop(
#'   "maize", "demo",
#'   stages = data.frame(stage_id = c("veg", "flower", "fill",
#'                                    "maturity"),
#'                       thermal_end = c(400, 800, 1200, 1600)),
#'   thermal = list(tbase = 10, tupper = 35),
#'   water = list(kc = 1.05, p = 0.5, root_depth_m = 1),
#'   source = "synthetic teaching")
#' b <- climaterisk_balance(
#'   w, crop, list(theta_fc = 0.30, theta_wp = 0.15,
#'                 elevation_m = 600), et0 = "hargreaves")
#' head(as.data.frame(b))
climaterisk_balance <- function(
  x,
  crop,
  soil,
  method = c("fao56", "bucket", "backend"),
  et0 = c("fao56_pm", "hargreaves", "provided"),
  irrigation = NULL,
  initial_depletion = 0,
  runoff = 0,
  capillary_rise = 0,
  backend = c("native", "pyfao56"),
  ...
) {
  if (!inherits(x,"acr_weather")) .acr_abort("{.arg x} must inherit from 'acr_weather'.")
  if (!.acr_is_crop(crop)) .acr_abort("{.arg crop} must be an AcrCrop.")
  if (!is.list(soil)) .acr_abort("{.arg soil} must be a named list.")
  method <- .acr_match_arg(method,c("fao56","bucket","backend"),"method")
  et0 <- .acr_match_arg(et0,c("fao56_pm","hargreaves","provided"),"et0")
  backend <- .acr_match_arg(backend,c("native","pyfao56"),"backend")
  if (method=="backend" || backend=="pyfao56") .acr_abort("The pyfao56/backend route is reserved for golden validation after the native kernel is locally validated.")
  d <- x$data
  .acr_required_cols(d,c("precip"),"water balance")
  n <- nrow(d)
  theta_fc <- soil$theta_fc; theta_wp <- soil$theta_wp
  if (!is.numeric(theta_fc)||length(theta_fc)!=1L||!is.finite(theta_fc)||!is.numeric(theta_wp)||length(theta_wp)!=1L||!is.finite(theta_wp)||theta_wp<0||theta_fc>1||theta_fc<=theta_wp) .acr_abort("soil must define volumetric fractions satisfying 0 <= theta_wp < theta_fc <= 1.")
  zr <- if (!is.null(crop@water$root_depth_m)) crop@water$root_depth_m else soil$root_depth_m
  if (is.null(zr) || !is.numeric(zr) || length(zr)!=1L || !is.finite(zr) || zr<=0) .acr_abort("A positive root_depth_m is required in crop@water or soil.")
  p <- if (is.null(crop@water$p)) 0.5 else crop@water$p
  if (!is.numeric(p)||length(p)!=1L||!is.finite(p)||p<0||p>1) .acr_abort("crop@water$p must lie in [0,1].")
  kc <- if (is.null(crop@water$kc)) 1 else crop@water$kc
  kc <- .acr_recycle_numeric(kc,n,"crop@water$kc")
  if (any(kc<0)) .acr_abort("Crop coefficient Kc cannot be negative.")
  taw <- 1000*(theta_fc-theta_wp)*zr; raw <- p*taw
  if (!is.numeric(initial_depletion)||length(initial_depletion)!=1L||!is.finite(initial_depletion)||initial_depletion<0||initial_depletion>taw) .acr_abort("initial_depletion must lie in [0, TAW].")
  irr <- if (is.null(irrigation)) rep(0,n) else .acr_recycle_numeric(irrigation,n,"irrigation")
  ro <- .acr_recycle_numeric(runoff,n,"runoff"); cr <- .acr_recycle_numeric(capillary_rise,n,"capillary_rise")
  if (any(irr<0)|any(ro<0)|any(cr<0)) .acr_abort("irrigation, runoff and capillary_rise cannot be negative.")
  dots <- list(...)
  humidity_method <- NA_character_; wind_height_m <- NA_real_
  if (et0=="provided") {
    if (is.null(dots$et0_values)) .acr_abort("et0='provided' requires et0_values in ... .")
    eto <- .acr_recycle_numeric(dots$et0_values,n,"et0_values")
  } else if (et0=="hargreaves") {
    .acr_required_cols(d,c("tmin","tmax"),"Hargreaves ET0")
    if (!".lat" %in% names(d)) .acr_abort("Hargreaves ET0 requires latitude in the weather object.")
    eto <- .acr_et0_hargreaves(d$tmin,d$tmax,d$.lat,d$.date)
  } else {
    .acr_required_cols(d,c("tmin","tmax","wind","radiation"),"FAO-56 Penman-Monteith ET0")
    if (any(d$wind<0,na.rm=TRUE)) .acr_abort("Wind speed cannot be negative for FAO-56 Penman-Monteith.")
    if (any(d$radiation<0,na.rm=TRUE)) .acr_abort("Solar radiation cannot be negative for FAO-56 Penman-Monteith.")
    if (!".lat" %in% names(d)) .acr_abort("FAO-56 Penman-Monteith ET0 requires latitude in the weather object.")
    elev <- if (!is.null(dots$elevation_m)) dots$elevation_m else if (!is.null(soil$elevation_m)) soil$elevation_m else if (!is.null(crop@metadata$elevation_m)) crop@metadata$elevation_m else NULL
    if (is.null(elev)||!is.numeric(elev)||length(elev)!=1L||!is.finite(elev)) .acr_abort("FAO-56 Penman-Monteith requires elevation_m in ... , soil, or crop metadata.")
    hum <- .acr_ea_daily(d)
    es_check <- (.acr_es(d$tmin)+.acr_es(d$tmax))/2
    if (any(!is.finite(hum$ea)) || any(hum$ea<0) || any(hum$ea>es_check*1.02)) .acr_abort("Actual vapour pressure/humidity inputs are physically inconsistent with daily saturation vapour pressure.")
    wind_height <- if (is.null(dots$wind_height_m)) 2 else dots$wind_height_m
    u2 <- .acr_wind_to_2m(d$wind,wind_height)
    humidity_method <- hum$method; wind_height_m <- wind_height
    eto <- .acr_et0_fao56(d$tmin,d$tmax,hum$ea,u2,d$radiation,d$.lat,d$.date,elev)
  }
  if (any(eto<0,na.rm=TRUE)) .acr_abort("ET0 cannot be negative.")
  dep <- ks <- etc_pot <- etc_adj <- unmet_et <- drainage <- closure <- numeric(n)
  for (site in unique(d$.site_id)) {
    ii <- which(d$.site_id == site)
    prev <- initial_depletion
    for (i in ii) {
      ks[i] <- if (prev <= raw || taw==raw) 1 else pmax(0,pmin(1,(taw-prev)/(taw-raw)))
      etc_pot[i] <- kc[i]*eto[i]
      demand <- ks[i]*etc_pot[i]
      pe <- pmax(0,d$precip[i]-ro[i])
      inflow <- pe + irr[i] + cr[i]
      available <- pmax(0, taw-prev+inflow)
      etc_adj[i] <- pmin(demand, available)
      unmet_et[i] <- pmax(0, demand-etc_adj[i])
      provisional <- prev - inflow + etc_adj[i]
      drainage[i] <- pmax(0,-provisional)
      dep[i] <- provisional + drainage[i]
      closure[i] <- dep[i] - (prev - pe - irr[i] - cr[i] + etc_adj[i] + drainage[i])
      prev <- dep[i]
    }
  }
  daily <- tibble::tibble(.site_id=d$.site_id,.date=d$.date,precip=d$precip,irrigation=irr,runoff=ro,capillary_rise=cr,
    et0=eto,kc=kc,ks=ks,etc_potential=etc_pot,etc_adjusted=etc_adj,unmet_et=unmet_et,taw=taw,raw=raw,depletion=dep,drainage=drainage,surplus=drainage,water_stress=(ks<1 | unmet_et>0))
  .acr_new_s3("acr_balance", daily=daily, closure=tibble::tibble(.site_id=d$.site_id,.date=d$.date,residual=closure),
    soil=soil,crop_water=crop@water,et0_method=et0,method=method,backend="native",
    diagnostics=list(max_abs_closure=max(abs(closure),na.rm=TRUE), initial_depletion=initial_depletion, humidity_method=humidity_method, wind_height_m=wind_height_m),
    provenance=.acr_provenance("climaterisk_balance",x$hash,list(crop_id=crop@crop_id)))
}

#' @exportS3Method
print.acr_balance <- function(x, ...) .acr_compact_print(x,"acr_balance",c(paste0("days: ",nrow(x$daily)),paste0("ET0: ",x$et0_method),paste0("max |closure|: ",format(x$diagnostics$max_abs_closure,digits=3))))
#' @exportS3Method
summary.acr_balance <- function(object, ...) tibble::tibble(mean_et0=mean(object$daily$et0,na.rm=TRUE),mean_ks=mean(object$daily$ks,na.rm=TRUE),stress_days=sum(object$daily$water_stress,na.rm=TRUE),total_drainage=sum(object$daily$drainage,na.rm=TRUE),max_depletion=max(object$daily$depletion,na.rm=TRUE))
#' @exportS3Method
as.data.frame.acr_balance <- function(x,row.names=NULL,optional=FALSE,...) as.data.frame(x$daily,row.names=row.names,optional=optional)
