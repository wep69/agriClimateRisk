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
