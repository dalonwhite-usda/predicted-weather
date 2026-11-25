source("R/us_boundary.R")

boundary <- .us_boundary_sf()
points <- sf::st_as_sf(
  data.frame(label = c("El Paso area", "Gulf water"),
             longitude = c(-106.5, -90), latitude = c(32.1, 25)),
  coords = c("longitude", "latitude"), crs = 4326
)
clipped_points <- .clip_sf_to_us(points, boundary)
stopifnot(
  nrow(clipped_points) == 1L,
  identical(clipped_points$label, "El Paso area"),
  identical(names(clipped_points), names(points))
)

raster <- terra::rast(
  nrows = 70, ncols = 140, xmin = -130, xmax = -60,
  ymin = 20, ymax = 55, crs = "EPSG:4326"
)
terra::values(raster) <- seq_len(terra::ncell(raster))
masked_raster <- .mask_raster_to_us(raster, boundary)
extracted <- terra::extract(
  masked_raster, matrix(c(-106.5, 32.1, -90, 25), ncol = 2, byrow = TRUE)
)[[1L]]
stopifnot(is.finite(extracted[1L]), is.na(extracted[2L]))

cat("US vector clipping and raster masking passed\n")
