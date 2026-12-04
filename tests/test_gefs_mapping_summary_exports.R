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

polygon_layer <- sf::st_sf(
  region = "Test region",
  geometry = sf::st_sfc(sf::st_polygon(list(rbind(
    c(-111, 30), c(-109, 30), c(-109, 32), c(-111, 32), c(-111, 30)
  ))), crs = 4326)
)
case_layer <- sf::st_sf(
  cases = 12L,
  Date = as.Date(c("2026-11-25", "2026-11-10", "2026-09-22", NA)),
  geometry = sf::st_sfc(
    sf::st_point(c(-110, 31)), sf::st_point(c(-109, 31)),
    sf::st_point(c(-108, 31)), sf::st_point(c(-107, 31)), crs = 4326
  )
)
case_style <- .gefs_style_external_dates(
  sf::st_drop_geometry(case_layer),
  list(
    field = "Date", reference_date = as.Date("2026-11-25"),
    breaks_days = c(14, 63),
    labels = c("0-14 days", "15-63 days", "Older than 63 days"),
    colors = c("#b22222", "#ff0000", "#b3b3b3")
  )
)
boundary_style <- .gefs_style_external_dates(
  data.frame(Date = as.Date(c(
    "2026-11-25", "2026-11-11", "2026-11-10", "2026-09-23", "2026-09-22"
  ))),
  list(
    field = "Date", reference_date = as.Date("2026-11-25"),
    breaks_days = c(14, 63),
    labels = c("0-14 days", "15-63 days", "Older than 63 days"),
    colors = c("#b22222", "#ff0000", "#b3b3b3")
  )
)
stopifnot(
  identical(case_style$color, c("#b22222", "#ff0000", "#b3b3b3", "#808080")),
  identical(case_style$fill_color, case_style$color),
  identical(boundary_style$color,
            c("#b22222", "#b22222", "#ff0000", "#ff0000", "#b3b3b3")),
  identical(case_style$legend$labels,
            c("0-14 days", "15-63 days", "Older than 63 days", "Date unavailable"))
)
polygon_file <- tempfile(fileext = ".geojson")
sf::st_write(polygon_layer, polygon_file, quiet = TRUE)

mapping_directory <- tempfile()
map_file <- tempfile(fileext = ".html")
create_gefs_map(
  products,
  forecast_day = as.Date("2026-11-25"),
  output_file = map_file,
  selfcontained = FALSE,
  smooth_factor = 1L,
  mapping_layers_directory = mapping_directory,
  external_layers = list(
    "External polygons" = polygon_file,
    "US cases" = list(
      data = case_layer, popup_fields = c("cases", "Date"),
      style = list(
        type = "date_groups", field = "Date",
        reference_date = as.Date("2026-11-25"), breaks_days = c(14, 63),
        labels = c("0-14 days", "15-63 days", "Older than 63 days"),
        colors = c("#b22222", "#ff0000", "#b3b3b3")
      )
    )
  )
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
  all(file.exists(file.path(mapping_directory, manifest$file))),
  grepl("External polygons", paste(readLines(map_file), collapse = ""), fixed = TRUE),
  grepl("US cases", paste(readLines(map_file), collapse = ""), fixed = TRUE),
  grepl("Older than 63 days", paste(readLines(map_file), collapse = ""), fixed = TRUE),
  grepl("cases", paste(readLines(map_file), collapse = ""), fixed = TRUE)
)

cached_data_directory <- tempfile()
cached_products_directory <- file.path(
  cached_data_directory, "20261125_00z", "products"
)
dir.create(cached_products_directory, recursive = TRUE)
products$file <- normalizePath(raster_file, winslash = "/")
utils::write.csv(
  products,
  file.path(cached_products_directory, "product_manifest.csv"),
  row.names = FALSE
)
cached_output_directory <- tempfile()
cached_maps <- create_gefs_maps_from_products(
  date = as.Date("2026-11-25"), cycle = 0L,
  data_directory = cached_data_directory,
  output_directory = cached_output_directory,
  smooth_factor = 1L,
  external_layers = list("US cases" = case_layer)
)
stopifnot(
  length(cached_maps$daily_maps) == 1L,
  file.exists(cached_maps$daily_maps),
  file.exists(cached_maps$first_map),
  grepl("US cases", paste(readLines(cached_maps$first_map), collapse = ""),
        fixed = TRUE)
)

cat("Mapping-layer export includes summaries only\n")
