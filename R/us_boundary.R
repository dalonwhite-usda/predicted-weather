.us_boundary_sf <- function() {
  if (!requireNamespace("rnaturalearth", quietly = TRUE)) {
    stop("Install required package(s): rnaturalearth.", call. = FALSE)
  }
  rnaturalearth::ne_countries(
    scale = "medium", country = "United States of America", returnclass = "sf"
  )
}

.clip_sf_to_us <- function(data, boundary = .us_boundary_sf()) {
  boundary <- sf::st_transform(boundary, sf::st_crs(data))
  clipped <- suppressWarnings(
    sf::st_intersection(data, sf::st_geometry(boundary))
  )
  clipped[!sf::st_is_empty(clipped), , drop = FALSE]
}

.mask_raster_to_us <- function(raster, boundary = .us_boundary_sf()) {
  boundary_raster_crs <- terra::project(terra::vect(boundary), terra::crs(raster))
  raster <- terra::crop(raster, boundary_raster_crs, snap = "out")
  terra::mask(raster, boundary_raster_crs)
}