\name{AcrCrop}
\alias{AcrCrop}
\title{Formal crop specification class}
\description{S7 class used internally and publicly to represent validated crop/cultivar
definitions. Prefer \code{climaterisk_crop()} for construction.}
\usage{
AcrCrop(
  crop_id,
  name,
  cultivar,
  stages,
  thermal,
  photoperiod,
  vernalization,
  chill,
  water,
  vulnerability,
  source,
  metadata
)
}
\arguments{
\item{crop_id}{Single non-empty crop identifier.}
\item{name}{Crop name.}
\item{cultivar}{Cultivar name (length 1).}
\item{stages}{Data frame of phenological stages with stage_id, label,
order, thermal_start and thermal_end; intervals contiguous.}
\item{thermal}{List with tbase/tupper thermal-time parameters.}
\item{photoperiod}{List of photoperiod parameters.}
\item{vernalization}{List of vernalization parameters.}
\item{chill}{List of chilling parameters.}
\item{water}{List of water-balance parameters (kc, p, root depth).}
\item{vulnerability}{List of stage vulnerability weights.}
\item{source}{Provenance label for the parameters.}
\item{metadata}{List of additional metadata.}
}
\references{
Vaughan, D. et al. S7: an object oriented system
successor to S3 and S4. R package. Specification objects only;
result objects remain S3 for interoperability.

McMaster, G. S. and Wilhelm, W. W. (1997). Growing degree-days:
one equation, two interpretations. Agricultural and Forest
Meteorology, 87(4), 291-300.
}
\seealso{
\code{\link{climaterisk_crop}}, \code{\link{climaterisk_stage}},
\code{\link{climaterisk_plan}}
}
\examples{
crop <- climaterisk_crop(
  "maize", "demo",
  stages = data.frame(
    stage_id = c("emergence", "vegetative", "flowering",
                 "grain_fill", "maturity"),
    thermal_end = c(50, 150, 200, 250, 300)),
  thermal = list(tbase = 10, tupper = 30),
  metadata = list(max_cycle_days = 120),
  source = "synthetic teaching profile")
S7::S7_inherits(crop, AcrCrop)
crop@stages
}
