\name{climaterisk_balance}
\alias{climaterisk_balance}
\title{Compute a daily crop root-zone water balance}
\usage{climaterisk_balance(x, crop, soil, method = c("fao56", "bucket", "backend"),
 et0 = c("fao56_pm", "hargreaves", "provided"), irrigation = NULL,
 initial_depletion = 0, runoff = 0, capillary_rise = 0,
 backend = c("native", "pyfao56"), ...)}
\arguments{
\item{x}{An \code{acr_weather} object.}
\item{crop}{An \code{AcrCrop}.}
\item{soil}{Soil water-parameter list.}
\item{method}{Water-balance method.}
\item{et0}{ET0 method.}
\item{irrigation}{Irrigation in mm/day.}
\item{initial_depletion}{Initial root-zone depletion in mm.}
\item{runoff}{Runoff in mm/day.}
\item{capillary_rise}{Capillary rise in mm/day.}
\item{backend}{Backend route.}
\item{...}{ET0 values, elevation, or backend settings.}
}
\value{An \code{acr_balance} object.}
\description{Implements a transparent FAO-56-style root-zone depletion balance.}
\references{
Allen, R. G. et al. (1998). Crop evapotranspiration: guidelines
for computing crop water requirements. FAO Irrigation and Drainage
Paper 56. Food and Agriculture Organization of the United Nations.
}
\seealso{
\code{\link{climaterisk_weather}}, \code{\link{climaterisk_crop}},
\code{\link{climaterisk_extremes}}

Extended executable examples are installed
in \file{inst/examples/climaterisk_balance.R}.
}
\examples{
w0 <- read.csv(system.file("extdata", "acr_demo_semiarid.csv",
                           package = "agriClimateRisk"))
w <- climaterisk_weather(
  w0, station = "station", lon = "lon", lat = "lat",
  variables = c(tmin = "tmin", tmax = "tmax", precip = "precip",
                rh = "rh", wind = "wind", radiation = "radiation"),
  units = c(tmin = "degC", tmax = "degC", precip = "mm", rh = "\%",
            wind = "m/s", radiation = "MJ/m2/day"))
crop <- climaterisk_crop(
  "maize", "demo",
  stages = data.frame(stage_id = c("veg", "flower", "fill",
                                   "maturity"),
                      thermal_end = c(400, 800, 1200, 1600)),
  thermal = list(tbase = 10, tupper = 35),
  water = list(kc = 1.05, p = 0.5, root_depth_m = 1),
  source = "synthetic teaching")
b <- climaterisk_balance(
  w, crop, list(theta_fc = 0.30, theta_wp = 0.15,
                elevation_m = 600), et0 = "hargreaves")
head(as.data.frame(b))
}
