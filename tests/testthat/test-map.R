test_that("sf point mapping preserves the supplied support", {
  skip_if_not_installed("sf")
  d <- utils::read.csv(system.file("extdata","acr_demo_spatial_risk.csv",package="agriClimateRisk"))
  out <- climaterisk_map(d,"heat_risk",backend="sf",method="native_grid")
  expect_s3_class(out,"acr_map")
  expect_s3_class(out$layer,"sf")
  expect_equal(nrow(out$layer),9)
  expect_equal(out$layer$heat_risk,d$heat_risk)
  expect_identical(out$interpolation,"none")
  expect_equal(summary(out)$mapped_geometries,9)
})

test_that("terra native grid retains risk and uncertainty layers", {
  skip_if_not_installed("terra")
  d <- utils::read.csv(system.file("extdata","acr_demo_spatial_risk.csv",package="agriClimateRisk"))
  out <- climaterisk_map(d,"heat_risk",backend="terra",method="native_grid")
  expect_s3_class(out,"acr_map")
  expect_s4_class(out$layer,"SpatRaster")
  expect_equal(terra::nlyr(out$layer),3)
  expect_true(all(c("heat_risk","lower","upper") %in% names(out$layer)))
  expect_equal(summary(out)$mapped_cells,9)
})

test_that("interpolation is never implicit in 0.5.0", {
  d <- utils::read.csv(system.file("extdata","acr_demo_spatial_risk.csv",package="agriClimateRisk"))
  expect_error(climaterisk_map(d,"heat_risk",method="interpolate"),"intentionally disabled")
})

test_that("sf joins reject duplicate result keys", {
  skip_if_not_installed("sf")
  d <- utils::read.csv(system.file("extdata","acr_demo_spatial_risk.csv",package="agriClimateRisk"))
  geom <- sf::st_as_sf(d,coords=c("lon","lat"),crs=4326,remove=FALSE)
  dup <- rbind(d,d[1,])
  expect_error(
    climaterisk_map(dup,"heat_risk",geometry=geom,backend="sf",method="join",join_by="site_id"),
    "duplicate spatial keys"
  )
})


test_that("chunked sf join preserves unchunked spatial values", {
  skip_if_not_installed("sf")
  d <- utils::read.csv(system.file("extdata","acr_demo_spatial_risk.csv",package="agriClimateRisk"))
  geom <- sf::st_as_sf(d,coords=c("lon","lat"),crs=4326,remove=FALSE)
  a <- climaterisk_map(d,"heat_risk",geometry=geom,backend="sf",method="join",join_by="site_id")
  b <- climaterisk_map(d,"heat_risk",geometry=geom,backend="sf",method="join",join_by="site_id",chunk_size=2L)
  expect_equal(a$layer$heat_risk,b$layer$heat_risk)
  expect_equal(a$coverage,b$coverage)
})
