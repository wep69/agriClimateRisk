library(agriClimateRisk)
d <- utils::read.csv(system.file("extdata", "acr_demo_spatial_risk.csv", package="agriClimateRisk"))

# Example 1: point risk layer with sf, preserving observed support and uncertainty
if (requireNamespace("sf", quietly=TRUE)) {
  m1 <- climaterisk_map(d, "heat_risk", backend="sf", method="native_grid")
} else {
  message("sf not installed; Example 1 skipped (declared).")
}

# Example 2: regular native grid with terra and lower/upper uncertainty layers
if (requireNamespace("terra", quietly=TRUE)) {
  m2 <- climaterisk_map(d, "heat_risk", backend="terra", method="native_grid")
} else {
  message("terra not installed; Example 2 skipped (declared).")
}

# Example 3: join an already computed agronomic metric to an sf polygon layer
if (requireNamespace("sf", quietly=TRUE)) {
  pts <- sf::st_as_sf(d, coords=c("lon","lat"), crs=4326, remove=FALSE)
  buffers <- sf::st_buffer(sf::st_transform(pts, 31985), dist=500)
  buffers$site_id <- d$site_id
  m3 <- climaterisk_map(d, "heat_risk", geometry=buffers, backend="sf",
    method="join", join_by="site_id")
} else {
  message("sf not installed; Example 3 skipped (declared).")
}
