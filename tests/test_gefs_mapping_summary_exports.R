source("R/gefs_forecast.R")

raster <- terra::rast(
  nrows = 20, ncols = 20, xmin = -115, xmax = -90,
  ymin = 23, ymax = 40, crs = "EPSG:4326"
)
terra::values(raster) <- seq(0.1, 0.9, length.out = terra::ncell(raster))
raster_file <- tempfile(fileext = ".tif")
terra::writeRaster(raster, raster_file, overwrite = TRUE)

summary_variables <- c(
  "soil_degree_days_7_day", "pupal_development_7_day",
  "future_stage_development_7_day"
)
summary_products <- expand.grid(
  variable = summary_variables,
  statistic = c("median", "p10", "p90"),
  stringsAsFactors = FALSE
)
summary_products$forecast_day <- as.Date("2026-11-25")
summary_products$members <- 31L
summary_products$file <- raster_file
weather_products <- data.frame(
  forecast_day = as.Date("2026-11-25"),
  variable = c("temperature_max_f", "precipitation_mm"),
  statistic = c("median", "probability_gt_25"),
  members = 31L,
  file = raster_file,
  stringsAsFactors = FALSE
)
products <- rbind(summary_products, weather_products)

mapping_directory <- tempfile()
map_file <- tempfile(fileext = ".html")
create_gefs_map(
  products,
  forecast_day = as.Date("2026-11-25"),
  output_file = map_file,
  selfcontained = FALSE,
  smooth_factor = 1L,
  mapping_layers_directory = mapping_directory
)
manifest <- utils::read.csv(
  file.path(mapping_directory, "mapping_layers_manifest.csv"),
  stringsAsFactors = FALSE
)
stopifnot(
  file.exists(map_file),
  nrow(manifest) == 9L,
  setequal(manifest$variable, summary_variables),
  all(manifest$statistic %in% c("median", "p10", "p90")),
  !any(grepl("temperature|precipitation", manifest$variable)),
  all(file.exists(file.path(mapping_directory, manifest$file)))
)

cat("Mapping-layer export includes summaries only\n")
