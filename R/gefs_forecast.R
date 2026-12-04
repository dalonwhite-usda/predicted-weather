source("R/adult_survival.R", local = TRUE)
source("R/pupae_development.R", local = TRUE)
source("R/us_boundary.R", local = TRUE)
source("R/gefs_external_layer_styles.R", local = TRUE)

gefs_default_bounds <- c(west = -118, east = -93, south = 23, north = 35)

# Check that all packages needed by the current pipeline stage are installed.
.require_gefs_packages <- function(packages) {
  unavailable <- packages[
    !vapply(packages, requireNamespace, quietly = TRUE, FUN.VALUE = logical(1))
  ]
  if (length(unavailable)) {
    stop("Install required package(s): ", paste(unavailable, collapse = ", "),
         call. = FALSE)
  }
}

# Validate and normalize the geographic extent used in NOMADS requests.
.validate_gefs_bounds <- function(bounds) {
  required_names <- c("west", "east", "south", "north")
  if (!is.numeric(bounds) || !all(required_names %in% names(bounds))) {
    stop("`bounds` must contain numeric west, east, south, and north values.",
         call. = FALSE)
  }
  bounds <- bounds[required_names]
  if (any(!is.finite(bounds)) || bounds["west"] >= bounds["east"] ||
      bounds["south"] >= bounds["north"]) {
    stop("`bounds` do not describe a valid geographic extent.", call. = FALSE)
  }
  bounds
}

# Build the NOAA filename for one ensemble member and forecast hour.
.gefs_file_name <- function(member, cycle, forecast_hour) {
  prefix <- if (member == "mean") "geavg" else member
  sprintf("%s.t%02dz.pgrb2a.0p50.f%03d", prefix, cycle, forecast_hour)
}

# Build a NOMADS filter URL for one requested GEFS subset.
.gefs_nomads_url <- function(date, cycle, member, forecast_hour, bounds) {
  bounds <- .validate_gefs_bounds(bounds)
  date <- format(as.Date(date), "%Y%m%d")
  directory <- sprintf("/gefs.%s/%02d/atmos/pgrb2ap5", date, cycle)
  query <- c(
    file = .gefs_file_name(member, cycle, forecast_hour),
    lev_2_m_above_ground = "on",
    lev_10_m_above_ground = "on",
    `lev_0-0.1_m_below_ground` = "on",
    lev_surface = "on",
    var_TMP = "on",
    var_TSOIL = "on",
    var_TMAX = "on",
    var_TMIN = "on",
    var_UGRD = "on",
    var_VGRD = "on",
    var_APCP = "on",
    subregion = "",
    toplat = unname(bounds["north"]),
    leftlon = unname(bounds["west"]),
    rightlon = unname(bounds["east"]),
    bottomlat = unname(bounds["south"]),
    dir = directory
  )
  encoded_query <- paste(
    utils::URLencode(names(query), reserved = TRUE),
    utils::URLencode(as.character(query), reserved = TRUE),
    sep = "=",
    collapse = "&"
  )
  paste0(
    "https://nomads.ncep.noaa.gov/cgi-bin/filter_gefs_atmos_0p50a.pl?",
    encoded_query
  )
}

# Identify a cached file that is large enough and has a valid GRIB header.
.is_grib_file <- function(path) {
  file.exists(path) && file.info(path)$size > 100L &&
    identical(rawToChar(readBin(path, "raw", n = 4L)), "GRIB")
}

.has_gefs_soil_temperature <- function(path) {
  if (!.is_grib_file(path)) return(FALSE)
  layers <- try(terra::rast(path), silent = TRUE)
  !inherits(layers, "try-error") &&
    any(grepl("Soil temperature", names(layers), ignore.case = TRUE))
}

# Download one file to a temporary path, validate it, and move it into cache.
.download_gefs_file <- function(url, destination, retries = 3L) {
  temporary <- paste0(destination, ".download")
  on.exit(unlink(temporary), add = TRUE)
  for (attempt in seq_len(retries)) {
    result <- try(
      suppressWarnings(utils::download.file(
        url, temporary, mode = "wb", quiet = TRUE, method = "libcurl"
      )),
      silent = TRUE
    )
    if (!inherits(result, "try-error") && .is_grib_file(temporary)) {
      if (!file.rename(temporary, destination)) {
        stop("Could not move downloaded file to ", destination, ".", call. = FALSE)
      }
      return(destination)
    }
  }
  stop("GEFS download failed after ", retries, " attempts: ", url, call. = FALSE)
}

#' Download a GEFS forecast subset from NOAA NOMADS
#'
#' @param date Model initialization date. Defaults to the current UTC date.
#' @param cycle Model cycle hour; the operational release uses 00Z.
#' @param members GEFS member identifiers. Defaults to the control and all 30
#'   perturbed members.
#' @param forecast_hours Forecast lead hours. Defaults to six-hour intervals
#'   through day 16.
#' @param bounds Named west, east, south, and north coordinates.
#' @param output_directory Directory used to cache raw GRIB2 subsets.
#' @param retries Number of attempts for each NOAA request.
#' @return A data frame describing the downloaded files.
download_gefs_forecast <- function(
    date = as.Date(format(Sys.time(), tz = "UTC")),
    cycle = 0L,
    members = c("gec00", sprintf("gep%02d", 1:30)),
    forecast_hours = seq.int(0L, 384L, by = 6L),
    bounds = gefs_default_bounds,
    output_directory = "data/gefs",
    retries = 3L) {
  # Validate inputs and create the run-specific raw-data cache.
  .require_gefs_packages("terra")
  date <- as.Date(date)
  bounds <- .validate_gefs_bounds(bounds)
  if (is.na(date) || length(cycle) != 1L || !cycle %in% c(0L, 6L, 12L, 18L)) {
    stop("Provide a valid date and a cycle of 0, 6, 12, or 18.", call. = FALSE)
  }
  if (!all(grepl("^(gec00|gep(0[1-9]|[12][0-9]|30))$", members))) {
    stop("Unknown GEFS member identifier.", call. = FALSE)
  }
  if (any(forecast_hours < 0L | forecast_hours > 384L |
          forecast_hours %% 6L != 0L)) {
    stop("Forecast hours must be six-hour intervals from 0 through 384.",
         call. = FALSE)
  }

  run <- sprintf("%s_%02dz", format(date, "%Y%m%d"), cycle)
  raw_directory <- file.path(output_directory, run, "raw")
  dir.create(raw_directory, recursive = TRUE, showWarnings = FALSE)
  requests <- expand.grid(
    member = members,
    forecast_hour = as.integer(forecast_hours),
    stringsAsFactors = FALSE
  )
  requests$file <- file.path(
    raw_directory,
    sprintf("%s_f%03d.grib2", requests$member, requests$forecast_hour)
  )

  # Reuse cache entries only when they contain the requested soil field.
  for (index in seq_len(nrow(requests))) {
    destination <- requests$file[index]
    if (!.has_gefs_soil_temperature(destination)) {
      if (.is_grib_file(destination)) unlink(destination)
      url <- .gefs_nomads_url(
        date, cycle, requests$member[index], requests$forecast_hour[index], bounds
      )
      .download_gefs_file(url, destination, retries)
    }
  }

  requests$date <- date
  requests$cycle <- cycle
  requests$valid_time <- as.POSIXct(date, tz = "UTC") +
    cycle * 3600 + requests$forecast_hour * 3600
  requests <- requests[c(
    "date", "cycle", "member", "forecast_hour", "valid_time", "file"
  )]
  # Record the complete request set, including files reused from cache.
  manifest_file <- file.path(output_directory, run, "download_manifest.csv")
  utils::write.csv(requests, manifest_file, row.names = FALSE)
  requests
}

# Return the first raster layer whose name matches a requested field pattern.
.gefs_layer <- function(data, pattern) {
  matches <- grep(pattern, names(data), ignore.case = TRUE)
  if (!length(matches)) NULL else data[[matches[1L]]]
}

# Read meteorological fields from one GRIB file and convert units for products.
.read_gefs_fields <- function(path) {
  data <- terra::rast(path)
  temperature <- .gefs_layer(data, "; Temperature \\[C\\]")
  soil_temperature_kelvin <- .gefs_layer(data, "Soil temperature \\[C\\]")
  soil_temperature_c <- if (is.null(soil_temperature_kelvin)) {
    NULL
  } else {
    soil_temperature_kelvin - 273.15
  }
  maximum_temperature <- .gefs_layer(data, "Maximum temperature")
  minimum_temperature <- .gefs_layer(data, "Minimum temperature")
  u_wind <- .gefs_layer(data, "u-component of wind") # east-west component of wind
  v_wind <- .gefs_layer(data, "v-component of wind") # north-south component of wind
  precipitation <- .gefs_layer(data, "Total precipitation")
  wind_speed <- if (!is.null(u_wind) && !is.null(v_wind)) {
    sqrt(u_wind^2 + v_wind^2) # horizontal wind speed
  } else {
    NULL
  }
  wind_direction <- if (!is.null(u_wind) && !is.null(v_wind)) {
    terra::lapp(c(u_wind, v_wind), function(u, v) {
      direction <- atan2(u, v) * 180 / pi
      (direction + 360) %% 360
    })
  } else {
    NULL
  }
  list(
    temperature_mean_f = if (is.null(temperature)) NULL else temperature * 9 / 5 + 32,
    temperature_soil_c = soil_temperature_c,
    temperature_max_f = if (is.null(maximum_temperature)) NULL else {
      maximum_temperature * 9 / 5 + 32
    },
    temperature_min_f = if (is.null(minimum_temperature)) NULL else {
      minimum_temperature * 9 / 5 + 32
    },
    precipitation_mm = precipitation,
    wind_max_mph = if (is.null(wind_speed)) NULL else wind_speed * 2.236936,
    wind_direction = wind_direction
  )
}

# Collapse a stack of rasters to one raster using the requested daily operation.
.circular_mean <- function(values) {
  values <- values[is.finite(values)]
  if (!length(values)) return(NA_real_)
  angle <- values * pi / 180
  direction <- atan2(mean(sin(angle)), mean(cos(angle))) * 180 / pi
  (direction + 360) %% 360
}

.aggregate_rasters <- function(rasters, method) {
  if (!length(rasters)) return(NULL)
  data <- terra::rast(rasters)
  switch(
    method,
    mean = terra::app(data, mean, na.rm = TRUE),
    min = terra::app(data, min, na.rm = TRUE),
    max = terra::app(data, max, na.rm = TRUE),
    sum = terra::app(data, sum, na.rm = TRUE),
    circular_mean = terra::app(data, .circular_mean)
  )
}

# Combine each member's six-hour fields into daily member-level products.
.daily_member_products <- function(member_manifest, timezone,
                                   soil_temperature_offset_c = 0) {
  fields <- lapply(member_manifest$file, .read_gefs_fields)
  local_day <- as.Date(format(member_manifest$valid_time, tz = timezone))
  period_counts <- table(local_day)
  days <- as.Date(names(period_counts[period_counts >= 4L]))
  methods <- c(
    temperature_mean_f = "mean",
    temperature_max_f = "max",
    temperature_min_f = "min",
    precipitation_mm = "sum",
    wind_max_mph = "max",
    wind_direction = "circular_mean"
  )
  products <- list()
  for (day in days) {
    forecast_day <- as.Date(day, origin = "1970-01-01")
    rows <- which(local_day == forecast_day)
    for (variable in names(methods)) {
      rasters <- Filter(Negate(is.null), lapply(fields[rows], `[[`, variable))
      product <- .aggregate_rasters(rasters, methods[[variable]])
      if (!is.null(product)) {
        products[[paste(forecast_day, variable, sep = "|")]] <- product
      }
    }
  }

  if (!"forecast_hour" %in% names(member_manifest) ||
      anyDuplicated(member_manifest$forecast_hour)) {
    stop("Survival requires unique forecast hours in the member manifest.",
         call. = FALSE)
  }
  forecast_day_count <- min(
    16L, floor(max(member_manifest$forecast_hour, na.rm = TRUE) / 24L)
  )
  expected_hours <- seq.int(6L, forecast_day_count * 24L, by = 6L)
  if (forecast_day_count < 1L ||
      !all(expected_hours %in% member_manifest$forecast_hour)) {
    stop("Survival requires one temperature forecast every six hours through at least one complete day.",
         call. = FALSE)
  }
  if (!length(days)) {
    stop("No complete local forecast day is available to anchor the survival product.",
         call. = FALSE)
  }

  daily_survival <- lapply(seq_len(forecast_day_count), function(day_index) {
    forecast_hours <- seq.int((day_index - 1L) * 24L + 6L,
                              day_index * 24L, by = 6L)
    rows <- match(forecast_hours, member_manifest$forecast_hour)
    temperature_rasters <- lapply(fields[rows], `[[`, "temperature_mean_f")
    if (any(vapply(temperature_rasters, is.null, logical(1)))) {
      stop("Temperature rasters are missing for a six-hour survival estimate.",
           call. = FALSE)
    }
    survival_rasters <- lapply(temperature_rasters, function(raster) {
      terra::app(raster, adult_survival_distro)
    })
    terra::app(terra::rast(survival_rasters), function(values) {
      valid <- is.finite(values)
      if (!any(valid)) NA_real_ else mean(values[valid])
    })
  })
  cumulative_survival <- terra::app(terra::rast(daily_survival), function(values) {
    if (any(!is.finite(values))) NA_real_ else prod(values)
  })
  survival_day <- as.Date(min(days), origin = "1970-01-01")
  survival_variable <- paste0("survival_", forecast_day_count, "_day")
  products[[paste(survival_day, survival_variable, sep = "|")]] <-
    cumulative_survival

  for (development_days in c(7L, 16L)) {
    final_hour <- development_days * 24L
    if (max(member_manifest$forecast_hour, na.rm = TRUE) < final_hour) next
    forecast_hours <- seq.int(0L, final_hour, by = 6L)
    rows <- match(forecast_hours, member_manifest$forecast_hour)
    if (anyNA(rows)) {
      stop("Pupal development requires complete six-hour temperatures through each requested horizon.",
           call. = FALSE)
    }
    temperature_rasters <- lapply(fields[rows], `[[`, "temperature_soil_c")
    if (any(vapply(temperature_rasters, is.null, logical(1)))) {
      stop("Soil temperature rasters are missing for pupal development integration.",
           call. = FALSE)
    }
    interval_days <- diff(forecast_hours) / 24
    increments <- lapply(seq_along(interval_days), function(index) {
      start_temperature <- temperature_rasters[[index]]
      end_temperature <- temperature_rasters[[index + 1L]]
      terra::lapp(c(start_temperature, end_temperature), function(start_c, end_c) {
        start_degree_days <- pmax(start_c + soil_temperature_offset_c - 5, 0)
        end_degree_days <- pmax(end_c + soil_temperature_offset_c - 5, 0)
        start_rate <- pupal_development_rate(
          start_c + soil_temperature_offset_c
        )
        end_rate <- pupal_development_rate(
          end_c + soil_temperature_offset_c
        )
        c(
          (start_rate + end_rate) / 2 * interval_days[index],
          (start_degree_days + end_degree_days) / 2 * interval_days[index]
        )
      })
    })
    interval_products <- terra::rast(increments)
    cumulative_development <- terra::app(interval_products[[seq.int(
      1L, terra::nlyr(interval_products), by = 2L
    )]], function(values) {
      if (any(!is.finite(values))) NA_real_ else min(1, sum(values))
    })
    development_variable <- paste0("pupal_development_", development_days, "_day")
    products[[paste(survival_day, development_variable, sep = "|")]] <-
      cumulative_development
    cumulative_degree_days <- terra::app(interval_products[[seq.int(
      2L, terra::nlyr(interval_products), by = 2L
    )]], function(values) {
      if (any(!is.finite(values))) NA_real_ else sum(values)
    })
    degree_day_variable <- paste0("soil_degree_days_", development_days, "_day")
    products[[paste(survival_day, degree_day_variable, sep = "|")]] <-
      cumulative_degree_days
  }
  products
}

# Calculate one ensemble statistic, including threshold exceedance probabilities.
.ensemble_statistic <- function(data, statistic) {
  if (statistic == "circular_mean") {
    return(terra::app(data, .circular_mean))
  }
  if (statistic == "median") {
    return(terra::app(data, stats::median, na.rm = TRUE))
  }
  if (startsWith(statistic, "probability_gt_") ||
      startsWith(statistic, "probability_lt_")) {
    direction <- if (startsWith(statistic, "probability_gt_")) ">" else "<"
    probability <- as.numeric(sub("^probability_(gt|lt)_", "", statistic))
    return(terra::app(data, function(values) {
      if (direction == ">") {
        mean(values > probability, na.rm = TRUE) * 100
      } else {
        mean(values < probability, na.rm = TRUE) * 100
      }
    }))
  }
  quantile_probability <- c(p10 = 0.1, p90 = 0.9)[[statistic]]
  terra::app(data, function(values) {
    stats::quantile(values, quantile_probability, na.rm = TRUE, names = FALSE)
  })
}

#' Process GEFS members into daily ensemble forecast products
#'
#' @param manifest A manifest returned by `download_gefs_forecast()`.
#' @param timezone IANA timezone used to define operational days.
#' @param thresholds Named thresholds for maximum temperature in degrees F,
#'   daily precipitation in mm, and maximum wind in mph.
#' @param output_directory Directory for member and ensemble GeoTIFF files.
#' @param soil_temperature_offset_c Calibration offset applied to GEFS 0-0.1 m
#'   soil temperature in degrees C.
#' @return A data frame describing the ensemble products.
process_gefs_forecast <- function(
    manifest,
    timezone = "America/Denver",
    thresholds = c(
      temperature_max_f = 20,
      precipitation_mm = 25.4,
      wind_max_mph = 25
    ),
    output_directory = NULL,
    soil_temperature_offset_c = 0) {
  # Validate the manifest and processing configuration before reading rasters.
  .require_gefs_packages("terra")
  required_columns <- c(
    "date", "cycle", "member", "forecast_hour", "valid_time", "file"
  )
  if (!is.data.frame(manifest) || !all(required_columns %in% names(manifest))) {
    stop("`manifest` must be returned by `download_gefs_forecast()`.", call. = FALSE)
  }
  if (!all(file.exists(manifest$file))) {
    stop("One or more files in the download manifest are missing.", call. = FALSE)
  }
  if (!timezone %in% OlsonNames()) {
    stop("`timezone` must be a recognized IANA timezone.", call. = FALSE)
  }
  if (!is.numeric(soil_temperature_offset_c) ||
      length(soil_temperature_offset_c) != 1L ||
      !is.finite(soil_temperature_offset_c)) {
    stop("`soil_temperature_offset_c` must be a finite numeric scalar.",
         call. = FALSE)
  }
  expected_thresholds <- c("temperature_max_f", "precipitation_mm", "wind_max_mph")
  if (!is.numeric(thresholds) || !all(expected_thresholds %in% names(thresholds))) {
    stop("`thresholds` must name temperature_max_f, precipitation_mm, and wind_max_mph.",
         call. = FALSE)
  }
  run <- sprintf(
    "%s_%02dz", format(as.Date(manifest$date[1L]), "%Y%m%d"), manifest$cycle[1L]
  )
  if (is.null(output_directory)) {
    output_directory <- file.path(dirname(dirname(manifest$file[1L])), "products")
  }
  member_directory <- file.path(output_directory, "members")
  ensemble_directory <- file.path(output_directory, "ensemble")
  dir.create(member_directory, recursive = TRUE, showWarnings = FALSE)
  dir.create(ensemble_directory, recursive = TRUE, showWarnings = FALSE)

  member_rows <- list()
  row_index <- 1L
  # Read every member's raw GRIB files, aggregate them by local day, and write
  # member-level GeoTIFFs for later ensemble calculations.
  for (member in unique(manifest$member)) {
    member_manifest <- manifest[manifest$member == member, , drop = FALSE]
    daily <- .daily_member_products(
      member_manifest, timezone, soil_temperature_offset_c
    )
    for (key in names(daily)) {
      parts <- strsplit(key, "|", fixed = TRUE)[[1L]]
      destination <- file.path(
        member_directory, sprintf("%s_%s_%s.tif", member, parts[1L], parts[2L])
      )
      terra::writeRaster(daily[[key]], destination, overwrite = TRUE,
                         gdal = c("COMPRESS=DEFLATE", "PREDICTOR=3"))
      member_rows[[row_index]] <- data.frame(
        member = member,
        forecast_day = as.Date(parts[1L]),
        variable = parts[2L],
        file = destination,
        stringsAsFactors = FALSE
      )
      row_index <- row_index + 1L
    }
  }
  member_products <- do.call(rbind, member_rows)

  groups <- unique(member_products[c("forecast_day", "variable")])
  product_rows <- list()
  row_index <- 1L
  # Stack corresponding member products and write ensemble summaries and
  # threshold-probability rasters for each day and variable.
  for (index in seq_len(nrow(groups))) {
    rows <- member_products$forecast_day == groups$forecast_day[index] &
      member_products$variable == groups$variable[index]
    ensemble <- terra::rast(member_products$file[rows])
    variable <- groups$variable[index]
    statistics <- if (variable == "wind_direction") {
      "circular_mean"
    } else {
      c("median", "p10", "p90")
    }
    if (variable %in% names(thresholds)) {
      prefix <- if (variable == "temperature_max_f") {
        "probability_lt_"
      } else {
        "probability_gt_"
      }
      statistics <- c(statistics, paste0(prefix, thresholds[[variable]]))
    }
    for (statistic in statistics) {
      product <- .ensemble_statistic(ensemble, statistic)
      safe_statistic <- gsub("\\.", "p", statistic)
      destination <- file.path(
        ensemble_directory,
        sprintf("%s_%s_%s.tif", groups$forecast_day[index], variable, safe_statistic)
      )
      terra::writeRaster(product, destination, overwrite = TRUE,
                         gdal = c("COMPRESS=DEFLATE", "PREDICTOR=3"))
      product_rows[[row_index]] <- data.frame(
        run = run,
        timezone = timezone,
        forecast_day = groups$forecast_day[index],
        variable = variable,
        statistic = statistic,
        members = sum(rows),
        file = destination,
        stringsAsFactors = FALSE
      )
      row_index <- row_index + 1L
    }
  }
  products <- do.call(rbind, product_rows)
  # The product manifest is the handoff from raster processing to visualization.
  utils::write.csv(products, file.path(output_directory, "product_manifest.csv"),
                   row.names = FALSE)
  products
}

# Choose a continuous color scale for a variable or probability layer.
.gefs_palette <- function(variable, probability = FALSE) {
  if (probability) return(c("#f7fbff", "#6baed6", "#08306b"))
  if (grepl("^survival_[0-9]+_day$", variable)) {
    return(c("#fff7bc", "#fec44f", "#d95f0e", "#993404"))
  }
  if (grepl("^pupal_development_[0-9]+_day$", variable)) {
    return(c("#ffffcc", "#fd8d3c", "#800026"))
  }
  if (grepl("^soil_degree_days_[0-9]+_day$", variable)) {
    return(c("#ffffd4", "#fe9929", "#cc4c02"))
  }
  if (grepl("(^|_)(degree_days|development)_[0-9]+_day$", variable)) {
    return(c("#edf8b1", "#7fcdbb", "#2c7fb8"))
  }
  switch(
    variable,
    temperature_max_f = c("#313695", "#ffffbf", "#a50026"),
    temperature_mean_f = c("#313695", "#ffffbf", "#a50026"),
    temperature_min_f = c("#313695", "#ffffbf", "#a50026"),
    precipitation_mm = c("#ffffff", "#74c476", "#00441b"),
    wind_max_mph = c("#ffffff", "#fdae6b", "#7f0000"),
    wind_direction = c("#440154", "#3b528b", "#21918c", "#5ec962", "#fde725", "#440154")
  )
}

# Convert internal variable names into labels shown in maps and charts.
.is_gefs_summary_variable <- function(variable) {
  grepl("(^|_)(degree_days|development)_[0-9]+_day$", variable)
}

.gefs_variable_label <- function(variable) {
  if (grepl("^survival_[0-9]+_day$", variable)) {
    days <- sub("^survival_([0-9]+)_day$", "\\1", variable)
    return(paste0(days, "-day cumulative survival"))
  }
  if (grepl("^pupal_development_[0-9]+_day$", variable)) {
    days <- sub("^pupal_development_([0-9]+)_day$", "\\1", variable)
    return(paste0(days, "-day cumulative pupal development"))
  }
  if (grepl("^soil_degree_days_[0-9]+_day$", variable)) {
    days <- sub("^soil_degree_days_([0-9]+)_day$", "\\1", variable)
    return(paste0(days, "-day soil degree-days (base 5 C)"))
  }
  labels <- c(
    temperature_mean_f = "Mean temperature (F)",
    temperature_max_f = "Maximum temperature (F)",
    temperature_min_f = "Minimum temperature (F)",
    precipitation_mm = "Precipitation (mm)",
    wind_max_mph = "Maximum sustained wind (mph)",
    wind_direction = "Wind direction (degrees)"
  )
  if (variable %in% names(labels)) return(unname(labels[[variable]]))
  gsub("_", " ", variable)
}

# Add optional external vector layers without imposing an upstream data schema.
.gefs_or_default <- function(value, default) {
  if (is.null(value)) default else value
}

.add_external_gefs_layers <- function(map, external_layers, existing_groups) {
  if (is.null(external_layers) || !length(external_layers)) {
    return(list(map = map, groups = character(), hidden_groups = character()))
  }
  .require_gefs_packages(c("sf", "htmltools"))
  if (!is.list(external_layers) || is.null(names(external_layers)) ||
      anyNA(names(external_layers)) || any(!nzchar(names(external_layers))) ||
      anyDuplicated(names(external_layers))) {
    stop("`external_layers` must be a named list with unique, non-empty names.",
         call. = FALSE)
  }
  if (any(names(external_layers) %in% existing_groups)) {
    stop("External layer names must differ from forecast layer names.",
         call. = FALSE)
  }

  groups <- names(external_layers)
  hidden_groups <- character()
  colors <- c("#c44536", "#087e8b", "#f0a202", "#3c6e71", "#7b2d26", "#5c8001")
  for (index in seq_along(external_layers)) {
    layer_name <- groups[index]
    specification <- external_layers[[index]]
    options <- list()
    if (inherits(specification, "sf") ||
        (is.character(specification) && length(specification) == 1L)) {
      layer_data <- specification
    } else if (is.list(specification) && !is.null(specification$data)) {
      options <- specification
      layer_data <- options$data
    } else {
      stop("Each external layer must be an sf object, a vector-file path, or a list with `data`.",
           call. = FALSE)
    }
    if (is.character(layer_data) && length(layer_data) == 1L) {
      if (!file.exists(layer_data)) {
        stop("External layer file does not exist: ", layer_data, call. = FALSE)
      }
      layer_data <- tryCatch(
        sf::st_read(layer_data, quiet = TRUE),
        error = function(error) {
          stop("Could not read external layer '", layer_name, "': ",
               conditionMessage(error), call. = FALSE)
        }
      )
    }
    if (!inherits(layer_data, "sf")) {
      stop("External layer '", layer_name, "' must resolve to an sf object.",
           call. = FALSE)
    }
    if (is.na(sf::st_crs(layer_data))) {
      stop("External layer '", layer_name, "' must have a defined CRS.",
           call. = FALSE)
    }
    layer_data <- sf::st_transform(layer_data, 4326)
    geometry_types <- unique(as.character(sf::st_geometry_type(
      layer_data, by_geometry = TRUE
    )))
    if (!length(geometry_types) || any(grepl("GEOMETRYCOLLECTION", geometry_types))) {
      stop("External layer '", layer_name, "' has unsupported geometry.",
           call. = FALSE)
    }

    color <- .gefs_or_default(
      options$color, colors[(index - 1L) %% length(colors) + 1L]
    )
    fill_color <- .gefs_or_default(options$fill_color, color)
    style <- NULL
    if (!is.null(options$style)) {
      style <- .gefs_style_external_layer(
        sf::st_drop_geometry(layer_data), options$style
      )
      color <- style$color
      fill_color <- style$fill_color
    }
    popup_fields <- .gefs_or_default(
      options$popup_fields, names(sf::st_drop_geometry(layer_data))
    )
    unknown_fields <- setdiff(popup_fields, names(sf::st_drop_geometry(layer_data)))
    if (length(unknown_fields)) {
      stop("Unknown popup field(s) for external layer '", layer_name, "': ",
           paste(unknown_fields, collapse = ", "), call. = FALSE)
    }
    popup <- NULL
    if (length(popup_fields)) {
      attributes <- sf::st_drop_geometry(layer_data)[, popup_fields, drop = FALSE]
      popup <- vapply(seq_len(nrow(attributes)), function(row) {
        fields <- vapply(popup_fields, function(field) {
          value <- as.character(attributes[[field]][row])
          if (is.na(value)) value <- ""
          paste0("<strong>", htmltools::htmlEscape(field), "</strong>: ",
                 htmltools::htmlEscape(value))
        }, character(1))
        paste(fields, collapse = "<br>")
      }, character(1))
    }

    common <- list(
      map = map, data = layer_data, group = layer_name,
      color = color, weight = .gefs_or_default(options$weight, 1),
      opacity = .gefs_or_default(options$opacity, 1), popup = popup
    )
    if (all(grepl("^(MULTI)?POLYGON$", geometry_types))) {
      map <- do.call(leaflet::addPolygons, c(common, list(
        fillColor = fill_color,
        fillOpacity = .gefs_or_default(options$fill_opacity, 0.3)
      )))
    } else if (all(grepl("^(MULTI)?LINESTRING$", geometry_types))) {
      map <- do.call(leaflet::addPolylines, common)
    } else if (all(grepl("^(MULTI)?POINT$", geometry_types))) {
      map <- do.call(leaflet::addCircleMarkers, c(common, list(
        radius = .gefs_or_default(options$radius, 5),
        fillColor = fill_color,
        fillOpacity = .gefs_or_default(options$fill_opacity, 0.8)
      )))
    } else {
      stop("External layer '", layer_name,
           "' must contain one geometry family: points, lines, or polygons.",
           call. = FALSE)
    }
    if (!is.null(style)) {
      map <- leaflet::addLegend(
        map, colors = style$legend$colors, labels = style$legend$labels,
        title = style$legend$title, position = style$legend$position,
        group = layer_name, opacity = 0.9
      )
    }
    if (!isTRUE(.gefs_or_default(options$show, FALSE))) {
      hidden_groups <- c(hidden_groups, layer_name)
    }
  }
  list(map = map, groups = groups, hidden_groups = hidden_groups)
}

#' Create an interactive daily GEFS ensemble map
#'
#' @param products A manifest returned by `process_gefs_forecast()`.
#' @param forecast_day Day to display; defaults to the first complete day.
#' @param output_file Destination HTML file.
#' @param selfcontained Whether to embed widget dependencies.
#' @param smooth_factor Integer raster upsampling factor. Values greater than
#'   one use bilinear interpolation for continuous layers.
#' @param external_layers Optional named list of sf objects, vector-file paths,
#'   or layer specifications with `data` plus optional style and popup fields.
#' @return The Leaflet widget, invisibly.
create_gefs_map <- function(
    products,
    forecast_day = sort(unique(products$forecast_day))[1L],
    output_file = "output/gefs_forecast_map.html",
    selfcontained = FALSE,
    smooth_factor = 4L,
    mapping_layers_directory = NULL,
    external_layers = NULL) {
  # Select the median and threshold layers plus survival uncertainty bounds.
  .require_gefs_packages(c(
    "terra", "leaflet", "htmlwidgets", "rnaturalearth", "rnaturalearthdata",
    "maps"
  ))
  forecast_day <- as.Date(forecast_day)
  if (length(smooth_factor) != 1L || !is.numeric(smooth_factor) ||
      !is.finite(smooth_factor) || smooth_factor < 1L ||
      smooth_factor != as.integer(smooth_factor)) {
    stop("`smooth_factor` must be a positive integer.", call. = FALSE)
  }
  smooth_factor <- as.integer(smooth_factor)
  selected <- products[
    products$forecast_day == forecast_day &
      (products$statistic %in% c("median", "circular_mean") |
       startsWith(products$statistic, "probability_gt_") |
       startsWith(products$statistic, "probability_lt_") |
            ((grepl("^survival_[0-9]+_day$", products$variable) |
              .is_gefs_summary_variable(products$variable)) &
        products$statistic %in% c("p10", "p90"))),
    , drop = FALSE
  ]
  if (!nrow(selected)) {
    stop("No GEFS products are available for ", forecast_day, ".", call. = FALSE)
  }
  map <- leaflet::leaflet(options = leaflet::leafletOptions(preferCanvas = TRUE))
  map <- leaflet::addProviderTiles(map, "Esri.WorldGrayCanvas", group = "Basemap")
  groups <- character(nrow(selected))
  mapping_layer_rows <- list()
  # Convert each selected GeoTIFF to a Leaflet raster overlay with its legend.
  for (index in seq_len(nrow(selected))) {
    probability <- startsWith(selected$statistic[index], "probability_gt_") ||
      startsWith(selected$statistic[index], "probability_lt_")
    label <- .gefs_variable_label(selected$variable[index])
    is_survival <- grepl("^survival_[0-9]+_day$", selected$variable[index])
    is_cumulative_development <- grepl(
      "^pupal_development_[0-9]+_day$", selected$variable[index]
    )
    is_degree_days <- grepl(
      "^soil_degree_days_[0-9]+_day$", selected$variable[index]
    )
    groups[index] <- if (is_survival || is_cumulative_development ||
                         is_degree_days || .is_gefs_summary_variable(
                           selected$variable[index]
                         )) {
      statistic_label <- c(
        median = "Median", p10 = "10th percentile", p90 = "90th percentile"
      )[[selected$statistic[index]]]
      paste(statistic_label, label)
    } else if (probability) {
      below <- startsWith(selected$statistic[index], "probability_lt_")
      threshold <- sub("^probability_(gt|lt)_", "", selected$statistic[index])
      paste0("Probability: ", label, if (below) " < " else " > ", threshold)
    } else if (selected$statistic[index] == "circular_mean") {
      paste0("Circular mean: ", label)
    } else {
      paste0("Median: ", label)
    }
    raster <- terra::rast(selected$file[index])
    if (is_cumulative_development) {
      raster <- terra::clamp(raster, lower = 0, upper = 1, values = TRUE)
    }
    is_summary_layer <- .is_gefs_summary_variable(
      selected$variable[index]
    ) && selected$statistic[index] %in% c("median", "p10", "p90")
    if (!is.null(mapping_layers_directory) && is_summary_layer) {
      dir.create(mapping_layers_directory, recursive = TRUE, showWarnings = FALSE)
      layer_file <- file.path(
        mapping_layers_directory,
        sprintf("%s_%s_%s.tif", forecast_day, selected$variable[index],
                gsub("\\.", "p", selected$statistic[index]))
      )
      terra::writeRaster(
        raster, layer_file, overwrite = TRUE,
        gdal = c("COMPRESS=DEFLATE", "PREDICTOR=3")
      )
      mapping_layer_rows[[index]] <- data.frame(
        forecast_day = forecast_day,
        variable = selected$variable[index],
        statistic = selected$statistic[index],
        layer = groups[index],
        format = "GeoTIFF",
        file = basename(layer_file),
        stringsAsFactors = FALSE
      )
    }
    smooth_layer <- smooth_factor > 1L &&
      selected$variable[index] != "wind_direction"
    if (smooth_layer) {
      raster <- terra::disagg(raster, fact = smooth_factor, method = "bilinear")
    }
    values <- terra::values(raster, na.rm = TRUE)
    domain <- if (grepl("^pupal_development_[0-9]+_day$", selected$variable[index])) {
      c(0, 1)
    } else if (probability) {
      c(0, 100)
    } else if (is_survival) {
      survival_days <- as.integer(sub(
        "^survival_([0-9]+)_day$", "\\1", selected$variable[index]
      ))
      c(0, 0.94^survival_days)
    } else if (selected$variable[index] == "wind_direction") {
      c(0, 360)
    } else {
      range(values, finite = TRUE)
    }
    palette <- leaflet::colorNumeric(
      .gefs_palette(selected$variable[index], probability), domain = domain,
      na.color = "transparent"
    )
    map <- leaflet::addRasterImage(
      map, raster, colors = palette, opacity = 0.7, group = groups[index],
      project = TRUE, method = if (smooth_layer) "bilinear" else "auto",
      maxBytes = 8 * 1024 * 1024
    )
    map <- leaflet::addLegend(
      map, pal = palette, values = values, title = groups[index],
      group = groups[index], position = "bottomright", opacity = 0.85
    )
  }
  external <- .add_external_gefs_layers(map, external_layers, groups)
  map <- external$map
  state_borders <- .us_state_borders()
  map <- leaflet::addPolylines(
    map, lng = state_borders$x, lat = state_borders$y, color = "#4d5156",
    weight = 1, opacity = 0.8, options = leaflet::pathOptions(interactive = FALSE)
  )
  overlay_groups <- c(groups, external$groups)
  map <- leaflet::addLayersControl(
    map, baseGroups = "Basemap", overlayGroups = overlay_groups,
    options = leaflet::layersControlOptions(collapsed = FALSE)
  )
  hidden_groups <- c(groups[-1L], external$hidden_groups)
  if (length(hidden_groups)) map <- leaflet::hideGroup(map, hidden_groups)
  if (length(mapping_layer_rows)) {
    manifest_path <- file.path(
      mapping_layers_directory, "mapping_layers_manifest.csv"
    )
    current_manifest <- do.call(rbind, mapping_layer_rows)
    if (file.exists(manifest_path)) {
      current_manifest <- rbind(
        utils::read.csv(manifest_path, stringsAsFactors = FALSE),
        current_manifest
      )
    }
    utils::write.csv(current_manifest, manifest_path, row.names = FALSE)
  }
  map <- leaflet::addControl(
    map,
    html = paste0(
      "<strong>NOAA GEFS daily forecast</strong><br>", forecast_day,
      "<br>Median and threshold probabilities from ", selected$members[1L],
      " members"
    ),
    position = "topleft"
  )
  # Save the widget; the forecast rasters are embedded while the basemap tiles
  # are requested by the browser from the configured provider.
  dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
  htmlwidgets::saveWidget(map, output_file, selfcontained = selfcontained)
  invisible(map)
}

gefs_border_locations <- data.frame(
  location = c("Nogales, AZ", "Douglas, AZ", "El Paso, TX", "Santa Teresa, NM",
               "Brownsville, TX"),
  longitude = c(-110.9342, -109.5453, -106.4850, -106.6394, -97.4975),
  latitude = c(31.3404, 31.3445, 31.7619, 31.8687, 25.9017)
)

#' Create GEFS point forecast charts for southern-border locations
#'
#' @param products A manifest returned by `process_gefs_forecast()`.
#' @param locations Data frame with location, longitude, and latitude columns.
#' @param output_file Destination PNG file.
#' @return The extracted chart data, invisibly.
create_gefs_point_charts <- function(
    products,
    locations = gefs_border_locations,
    output_file = "output/gefs_point_forecasts.png") {
  # Extract median and percentile values at the configured border locations.
  .require_gefs_packages(c("terra", "ggplot2"))
  required_columns <- c("location", "longitude", "latitude")
  if (!is.data.frame(locations) || !all(required_columns %in% names(locations))) {
    stop("`locations` must contain location, longitude, and latitude columns.",
         call. = FALSE)
  }
  selected <- products[
    products$statistic %in% c("median", "p10", "p90") &
      products$variable %in% c(
        "temperature_max_f", "precipitation_mm", "wind_max_mph"
      ),
    , drop = FALSE
  ]
  points <- as.matrix(locations[c("longitude", "latitude")])
  extracted <- lapply(seq_len(nrow(selected)), function(index) {
    extracted_values <- terra::extract(terra::rast(selected$file[index]), points)
    values <- extracted_values[[ncol(extracted_values)]]
    data.frame(
      location = locations$location,
      forecast_day = as.Date(selected$forecast_day[index]),
      variable = selected$variable[index],
      statistic = selected$statistic[index],
      value = values,
      stringsAsFactors = FALSE
    )
  })
  chart_data <- do.call(rbind, extracted)
  chart_data <- reshape(
    chart_data,
    idvar = c("location", "forecast_day", "variable"),
    timevar = "statistic", direction = "wide"
  )
  names(chart_data) <- sub("^value\\.", "", names(chart_data))
  chart_data$variable <- factor(
    chart_data$variable,
    levels = c("temperature_max_f", "precipitation_mm", "wind_max_mph"),
    labels = c("Maximum temperature (F)", "Daily precipitation (mm)",
               "Maximum sustained wind (mph)")
  )
  # Plot one panel per variable and location, with the ensemble range shaded.
  forecast_day <- location <- median <- p10 <- p90 <- NULL
  plot <- ggplot2::ggplot(
    chart_data,
    ggplot2::aes(x = forecast_day, y = median, group = location, color = location)
  ) +
    ggplot2::geom_ribbon(
      ggplot2::aes(ymin = p10, ymax = p90, fill = location),
      alpha = 0.12, color = NA
    ) +
    ggplot2::geom_line(linewidth = 0.7) +
    ggplot2::geom_point(size = 1.2) +
    ggplot2::facet_grid(variable ~ location, scales = "free_y") +
    ggplot2::scale_x_date(date_breaks = "4 days", date_labels = "%b %d") +
    ggplot2::labs(x = NULL, y = NULL, color = NULL, fill = NULL,
                  title = "NOAA GEFS southern-border point forecasts",
                  subtitle = "Median with 10th-90th percentile ensemble range") +
    ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(
      legend.position = "none",
      panel.grid.minor = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1)
    )
  dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
  ggplot2::ggsave(output_file, plot, width = 14, height = 8, dpi = 160)
  invisible(chart_data)
}

#' Rebuild GEFS maps from already processed forecast products
#'
#' @param date Model initialization date.
#' @param cycle Model cycle hour.
#' @param data_directory Directory containing cached GEFS products.
#' @param output_directory Visualization output directory.
#' @param smooth_factor Integer upsampling factor used for continuous map layers.
#' @param external_layers Optional named list of vector layers to add to each map.
#' @return A list of paths to the timestamped daily and first-day maps.
create_gefs_maps_from_products <- function(
    date = as.Date(format(Sys.time(), tz = "UTC")),
    cycle = 0L,
    data_directory = "data/gefs",
    output_directory = "output/gefs",
    smooth_factor = 4L,
    external_layers = NULL) {
  date <- as.Date(date)
  if (length(date) != 1L || is.na(date) || length(cycle) != 1L ||
      !cycle %in% c(0L, 6L, 12L, 18L)) {
    stop("Provide a valid date and a cycle of 0, 6, 12, or 18.", call. = FALSE)
  }
  run <- sprintf("%s_%02dz", format(date, "%Y%m%d"), cycle)
  manifest_file <- file.path(
    data_directory, run, "products", "product_manifest.csv"
  )
  if (!file.exists(manifest_file)) {
    stop("Processed GEFS product manifest not found: ", manifest_file,
         call. = FALSE)
  }
  products <- utils::read.csv(manifest_file, stringsAsFactors = FALSE)
  required_columns <- c("forecast_day", "variable", "statistic", "members", "file")
  if (!all(required_columns %in% names(products))) {
    stop("The GEFS product manifest is missing required columns.", call. = FALSE)
  }
  products$forecast_day <- as.Date(products$forecast_day)
  if (!nrow(products) || anyNA(products$forecast_day) ||
      !all(file.exists(products$file))) {
    stop("The GEFS product manifest is empty or references missing products.",
         call. = FALSE)
  }

  base_stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
  run_stamp <- base_stamp
  suffix <- 1L
  while (file.exists(file.path(
    output_directory, paste0("forecast_map_", run_stamp, ".html")
  )) || dir.exists(file.path(output_directory, "daily_maps", run_stamp))) {
    run_stamp <- paste0(base_stamp, "_", suffix)
    suffix <- suffix + 1L
  }
  map_directory <- file.path(output_directory, "daily_maps", run_stamp)
  daily_maps <- character()
  for (forecast_day in sort(unique(products$forecast_day))) {
    output_file <- file.path(map_directory, paste0(forecast_day, ".html"))
    create_gefs_map(
      products, forecast_day = forecast_day, output_file = output_file,
      smooth_factor = smooth_factor, external_layers = external_layers
    )
    daily_maps <- c(daily_maps, output_file)
  }
  first_map <- file.path(
    output_directory, paste0("forecast_map_", run_stamp, ".html")
  )
  create_gefs_map(
    products, forecast_day = sort(unique(products$forecast_day))[1L],
    output_file = first_map, smooth_factor = smooth_factor,
    external_layers = external_layers
  )
  invisible(list(daily_maps = daily_maps, first_map = first_map))
}

#' Download, process, and visualize the operational GEFS release
#'
#' @param date Model initialization date.
#' @param cycle Model cycle hour.
#' @param bounds Southern-border download bounds.
#' @param timezone Timezone used for daily aggregation.
#' @param thresholds Operational probability thresholds.
#' @param data_directory Raw and processed data directory.
#' @param output_directory Visualization output directory.
#' @param members Ensemble members to download.
#' @param forecast_hours Forecast lead hours to download.
#' @param smooth_factor Integer upsampling factor used for continuous map layers.
#' @param soil_temperature_offset_c Calibration offset applied to GEFS 0-0.1 m
#'   soil temperature in degrees C.
#' @return A list containing download and product manifests.
create_gefs_release <- function(
    date = as.Date(format(Sys.time(), tz = "UTC")),
    cycle = 0L,
    bounds = gefs_default_bounds,
    timezone = "America/Denver",
    thresholds = c(
      temperature_max_f = 20,
      precipitation_mm = 25.4,
      wind_max_mph = 25
    ),
    data_directory = "data/gefs",
    output_directory = "output/gefs",
    members = c("gec00", sprintf("gep%02d", 1:30)),
    forecast_hours = seq.int(0L, 384L, by = 6L),
    smooth_factor = 4L,
    soil_temperature_offset_c = 0,
    external_layers = NULL) {
  # Stage 1: download or reuse the raw GEFS files for this model run.
  downloads <- download_gefs_forecast(
    date = date, cycle = cycle, members = members,
    forecast_hours = forecast_hours, bounds = bounds,
    output_directory = data_directory
  )
  run <- sprintf("%s_%02dz", format(as.Date(date), "%Y%m%d"), cycle)
  base_stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
  run_stamp <- base_stamp
  suffix <- 1L
  while (file.exists(file.path(
    output_directory, paste0("forecast_map_", run_stamp, ".html")
  )) || dir.exists(file.path(output_directory, "mapping_layers", run_stamp)) ||
  file.exists(file.path(
    output_directory, "point_forecasts",
    paste0("point_forecasts_", run_stamp, ".png")
  ))) {
    run_stamp <- paste0(base_stamp, "_", suffix)
    suffix <- suffix + 1L
  }
  # Stage 2: turn raw fields into daily member and ensemble GeoTIFF products.
  products <- process_gefs_forecast(
    downloads, timezone = timezone, thresholds = thresholds,
    output_directory = file.path(data_directory, run, "products"),
    soil_temperature_offset_c = soil_temperature_offset_c
  )
  product_days <- sort(unique(products$forecast_day))
  map_directory <- file.path(output_directory, "daily_maps", run_stamp)
  mapping_layers_directory <- file.path(
    output_directory, "mapping_layers", run_stamp
  )
  # Stage 3: write one interactive map for every available forecast day.
  for (forecast_day in product_days) {
    map_day <- as.Date(forecast_day, origin = "1970-01-01")
    create_gefs_map(
      products, forecast_day = map_day,
      output_file = file.path(map_directory, paste0(map_day, ".html")),
      smooth_factor = smooth_factor,
      mapping_layers_directory = mapping_layers_directory,
      external_layers = external_layers
    )
  }
  first_map_day <- as.Date(product_days[1L], origin = "1970-01-01")
  # Also write a convenient first-day map at the top-level output path.
  create_gefs_map(
    products, forecast_day = first_map_day,
    output_file = file.path(
      output_directory, paste0("forecast_map_", run_stamp, ".html")
    ),
    smooth_factor = smooth_factor,
    external_layers = external_layers
  )
  # Stage 4: write the multi-location point forecast chart.
  create_gefs_point_charts(
    products,
    output_file = file.path(
      output_directory, "point_forecasts",
      paste0("point_forecasts_", run_stamp, ".png")
    )
  )
  invisible(list(downloads = downloads, products = products))
}