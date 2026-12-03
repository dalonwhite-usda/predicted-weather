# Load the helper functions and the create_gefs_release() pipeline.
source("R/gefs_forecast.R")

# Use an explicit environment variable when supplied; otherwise use today's
# UTC model date because GEFS run dates are defined in UTC.
date_value <- Sys.getenv(
  "GEFS_DATE", format(as.Date(format(Sys.time(), tz = "EST")), "%Y-%m-%d")
)
cycle_value <- as.integer(Sys.getenv("GEFS_CYCLE", "0"))


# # This override selects a specific cached or published model run for testing.
# date_value = as.Date("2026-11-02")

# Pass the selected run to the main pipeline, which downloads, processes, and
# visualizes the forecast.
cat("Creating NOAA GEFS release for", date_value, sprintf("%02dZ\n", cycle_value))
create_gefs_release(
  date = as.Date(date_value),
  cycle = cycle_value,
  external_layers = list(
    "Dispersal area" = "C:\\Users\\Dalon.White\\OneDrive - USDA\\Desktop\\NWSD\\latest_spatial_files\\dispersal_area.gpkg",
    "US cases" = list(
      data = "C:\\Users\\Dalon.White\\OneDrive - USDA\\Desktop\\NWSD\\latest_spatial_files\\us_cases.gpkg",
      popup_fields = c("Date", "Status"),
      style = list(
        type = "date_groups",
        field = "Date",
        reference_date = Sys.Date(),
        breaks_days = c(14, 63),
        labels = c("0-14 days", "15-63 days", "Older than 63 days"),
        colors = c("#b22222", "#ff0000", "#b3b3b3"),
        title = "Case age"
      )
    )
  )
)
cat("GEFS release written to output/gefs\n")
