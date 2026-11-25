if (!requireNamespace("terra", quietly = TRUE)) {
  stop("Install terra to run the GEFS integration test.", call. = FALSE)
}
source("R/gefs_forecast.R")

original_reader <- .read_gefs_fields
.read_gefs_fields <- function(path) {
  temperature <- terra::rast(
    nrows = 2, ncols = 2, xmin = 0, xmax = 2, ymin = 0, ymax = 2
  )
  terra::values(temperature) <- rep(82.4, 4)
  soil_temperature <- temperature - 32
  terra::values(soil_temperature) <- rep(28, 4)
  list(temperature_mean_f = temperature, temperature_soil_c = soil_temperature)
}

forecast_hours <- seq.int(0L, 384L, by = 6L)
manifest <- data.frame(
  date = as.Date("2026-01-01"),
  cycle = 0L,
  member = "gec00",
  forecast_hour = forecast_hours,
  valid_time = as.POSIXct("2026-01-01", tz = "UTC") + forecast_hours * 3600,
  file = paste0("synthetic-f", forecast_hours),
  stringsAsFactors = FALSE
)
products <- .daily_member_products(manifest, "UTC")
.read_gefs_fields <- original_reader

for (days in c(7L, 16L)) {
  variable <- paste0("pupal_development_", days, "_day")
  raster <- products[[grep(variable, names(products), value = TRUE)[1L]]]
  expected <- min(1, days * pupal_development_rate(28))
  stopifnot(max(abs(terra::values(raster) - expected)) < 1e-4)

  degree_day_variable <- paste0("soil_degree_days_", days, "_day")
  degree_day_raster <- products[[grep(
    degree_day_variable, names(products), value = TRUE
  )[1L]]]
  stopifnot(max(abs(terra::values(degree_day_raster) - days * (28 - 5))) < 1e-4)
}

high_temperature <- terra::rast(
  nrows = 2, ncols = 2, xmin = 0, xmax = 2, ymin = 0, ymax = 2
)
terra::values(high_temperature) <- rep(140, 4)
high_soil_temperature <- high_temperature
terra::values(high_soil_temperature) <- rep(50, 4)
.read_gefs_fields <- function(path) {
  list(temperature_mean_f = high_temperature,
       temperature_soil_c = high_soil_temperature)
}
products <- .daily_member_products(manifest, "UTC")
.read_gefs_fields <- original_reader

for (days in c(7L, 16L)) {
  variable <- paste0("pupal_development_", days, "_day")
  raster <- products[[grep(variable, names(products), value = TRUE)[1L]]]
  stopifnot(all(terra::values(raster) == 1))
  degree_day_variable <- paste0("soil_degree_days_", days, "_day")
  degree_day_raster <- products[[grep(
    degree_day_variable, names(products), value = TRUE
  )[1L]]]
  stopifnot(all(terra::values(degree_day_raster) == days * (50 - 5)))
}

ensemble <- terra::rast(lapply(1:10, function(value) {
  raster <- terra::rast(nrows = 1, ncols = 1, xmin = 0, xmax = 1, ymin = 0, ymax = 1)
  terra::values(raster) <- value
  raster
}))
p10 <- .ensemble_statistic(ensemble, "p10")
p90 <- .ensemble_statistic(ensemble, "p90")
stopifnot(
  abs(terra::values(p10)[1L] - 1.9) < 1e-6,
  abs(terra::values(p90)[1L] - 9.1) < 1e-6
)

cat("7/16-day development and degree-day integration plus ensemble quantiles OK\n")
