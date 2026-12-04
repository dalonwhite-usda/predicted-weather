# predicted-weather

Build an interactive Leaflet map of forward temperature and precipitation
forecasts for operational decision making.

## Inputs

Download the temperature and precipitation KMZ or ZIP forecasts from the
[Climate Prediction Center GIS data page][cpc] for each of these periods:

- 6–10 day
- 8–14 day
- 3–4 week
- 30–90 day

Keep the files locally (the `data/` directory is ignored by Git). The mapping
function accepts an optional dispersal polygon as an `sf` object or as any
vector file readable by `sf`, including KMZ/KML, GeoJSON, GeoPackage, and
shapefile.

There is no CPC download function in this project. Download the desired KMZ or
ZIP files from the GIS data page, place them in `data/active`, and update the
paths in `forecast_files` before creating the map. `create_forecast_map()` only
reads the files at the paths you provide. The separate GEFS workflow has its
own downloader, but it does not download CPC outlook files.

## Setup

Install R and the required packages:

```r
install.packages(c(
  "sf", "leaflet", "htmlwidgets", "rnaturalearth", "rnaturalearthdata",
  "maps"
))
```

For a single-file HTML output, `htmlwidgets` also requires Pandoc. Set
`selfcontained = FALSE` if Pandoc is unavailable; this creates the HTML file
and a neighboring dependency directory.

## Create the map

From the repository root, run the following code in the R console. You can also
save it as a separate `.R` file and run that file. The `forecast_files` object is
created by this code and then passed to `create_forecast_map()`; the mapping
function does not read the README or automatically scan `data/active`.

```r
source("R/create_forecast_map.R")

forecast_files <- c(
  temperature_6_10_day = "data/active/610temp_20261101.kmz",
  temperature_8_14_day = "data/active/814temp_20261101.kmz",
  precipitation_6_10_day = "data/active/610prcp_20261101.kmz",
  precipitation_8_14_day = "data/active/814prcp_20261101.kmz"
)

create_forecast_map(
  forecast_files,
  output_file = "output/forecast_map.html"
)
```

Open `output/forecast_map.html` in a browser. The layer control can independently
show or hide every forecast and the dispersal polygon. The two 6–10 day layers
are shown initially; the other forecasts remain available in the control.
Forecast features are shaded by above/below-normal category and probability,
and hovering shows the feature label from the CPC file. If you have a dispersal
polygon, add `dispersal_polygon = "path/to/polygon.geojson"` to the function call.
CPC vector forecasts, dispersal features, and GEFS raster overlays retain their
full source extent; US state borders are drawn over the map for geographic
reference. State outlines come from the locally installed `maps` package and
include the contiguous 48 states and DC; this dataset does not include Alaska,
Hawaii, or Puerto Rico. Map rendering does not download boundary files.

The names on the left side of `forecast_files` are the layer keys; the
paths on the right side are the downloaded filenames. They do not need to match.
Each forecast input can be a KMZ or a ZIP containing KML or shapefile files.
The 3–4 week and 30–90 day temperature and precipitation layers are optional.
The map Rmd includes the locally available 3–4 week files. To include 30–90 day
layers, set `CPC_TEMPERATURE_30_90_DAY` and/or
`CPC_PRECIPITATION_30_90_DAY` to the corresponding downloaded file paths before
rendering `R/create_forecast_map.Rmd`; each supplied layer appears in the map
control. The Rmd writes the result to `output/forecast_map.html`.

[cpc]: https://www.cpc.ncep.noaa.gov/products/GIS/GIS_DATA/

## GEFS daily forecasts

The GEFS workflow complements the CPC anomaly outlook with actual forecast
temperature, precipitation, and sustained wind. It downloads all 31 ensemble
members from the NOAA NOMADS 0.5 degree product at six-hour intervals through
forecast hour 384. Requests are limited to the southern-border region
(`-118` to `-93` longitude and `23` to `35` latitude).

Install the additional raster and plotting packages:

```r
install.packages(c(
  "terra", "ggplot2", "rnaturalearth", "rnaturalearthdata", "maps"
))
```

Run the latest 00Z release from the repository root:

```powershell
Rscript R/run_gefs_release.R
```

To update map layers from the latest spatial files without downloading or
reprocessing GEFS, run the map-only script:

```powershell
Rscript R/run_gefs_map_update_only.R
```

It reads the existing `data/gefs/<run>/products/product_manifest.csv` and
rebuilds timestamped daily maps plus the top-level first-day map. The selected
run must already have processed products in the local cache. Set `GEFS_DATE`
and `GEFS_CYCLE` as above to choose a different cached run. Update the external
layer paths in `R/run_gefs_map_update_only.R` when the `latest_spatial_files`
files change.

To reproduce a particular model run, set the initialization date and cycle:

```powershell
$env:GEFS_DATE = "2026-11-02"
$env:GEFS_CYCLE = "0"
Rscript R/run_gefs_release.R
```

Raw responses are cached under `data/gefs/<run>/raw`, so an interrupted or
repeated release only downloads missing files. Complete local days are
aggregated in the Mountain time zone. The default operational products are:

- daily mean, maximum, and minimum 2 m temperature in degrees Fahrenheit
- daily accumulated precipitation in millimeters
- daily maximum 10 m sustained wind in miles per hour
- daily circular-mean 10 m wind direction in degrees
- cumulative pupal development over 7- and 16-day forecast windows
- cumulative soil degree-days above a 5 C base over 7- and 16-day windows
- ensemble median and 10th and 90th percentiles
- probabilities of maximum temperature above 100 F, precipitation above
  25.4 mm, and sustained wind above 25 mph

Processed GeoTIFF files and CSV manifests remain under the run's `products`
directory. The daily maps include wind direction as a selectable circular-mean
layer. Every release writes timestamped output files so earlier results are not
overwritten: `output/gefs/forecast_map_<timestamp>.html`,
`output/gefs/point_forecasts/point_forecasts_<timestamp>.png`, and daily HTML
maps under `output/gefs/daily_maps/<timestamp>`. The chart covers Nogales,
Douglas, El Paso, Santa Teresa, and Brownsville across available forecast days.

Each release writes only summary layers to
`output/gefs/mapping_layers/<timestamp>`: soil degree-days, pupal development,
each with median, 10th-percentile, and 90th-percentile rasters. Daily weather
layers remain in the interactive map but are not copied into this export
folder. `mapping_layers_manifest.csv` lists each exported layer's forecast day,
variable, statistic, display label, and filename. The numeric, georeferenced
GeoTIFFs are directly usable in ArcGIS; Google Earth Pro can open them as image
overlays. Exports remain at native GEFS grid resolution rather than the
upsampled display resolution. The export recognizes summary variable names
ending in `_degree_days_<n>_day` or `_development_<n>_day`, so similarly named
future summary products can be included without exporting weather fields. The
current pipeline generates soil degree-day and pupal-development summaries.



Optional externally processed vector data can be added to every GEFS daily map
and the top-level first-day map by passing `external_layers` to
`create_gefs_release()`. Supply a named list of `sf` objects or paths readable
by `sf` (for example GeoJSON, GeoPackage, shapefile, KML, or KMZ). Layer names
become the map controls; points, lines, and polygons are rendered automatically.
For per-layer settings, use a list with `data` and optional `color`,
`fill_color`, `fill_opacity`, `weight`, `opacity`, `radius`, `popup_fields`,
`show` (false by default), and `style`. The `date_groups` style assigns a
color to each feature according to its age. Its `breaks_days`, `labels`, and
`colors` vectors define the groups; `reference_date` defaults to the current
date, while `missing_color` controls features without a date. Keep the date
styling logic in `R/gefs_external_layer_styles.R`; the map renderer only
dispatches the selected style type and applies its result. For example:

```r
external_layers <- list(
  "Dispersal polygons" = "data/external/dispersal.geojson",
  "US cases" = list(
    data = "data/external/us_cases.gpkg",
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
  ),
  "Mexico cases" = list(
    data = "data/external/mexico_cases.geojson",
    popup_fields = c("date", "cases"),
    color = "#087e8b",
    fill_color = "#087e8b"
  )
)

create_gefs_release(external_layers = external_layers)
```

The upstream project can choose its own processing and file format as long as
it supplies georeferenced vector data. External layers are not clipped to the
US forecast mask, so Mexico features remain visible. `popup_fields` controls
which attributes appear when a feature is clicked. The maps do not copy source
files into the GEFS release output.



Pupal development uses a bounded sigmoid rate curve with 0 development/day at
5 C, 0.17/day at 45 C, half-rate at 22.5 C, and approximately 0.14/day at 28 C.
The model predicts approximately 0.0144, 0.0279, and 0.1400 development/day at
15, 17, and 28 C, respectively. These are model prediction checks, not
independent biological validation observations. Pupal development uses GEFS
TSOIL at 0–0.1 m below ground, requested from NOMADS with the `TSOIL` field and
`0–0.1 m below ground` level. The downloaded values are Kelvin despite the
GRIB metadata text identifying Celsius, so the pipeline converts them to
Celsius before applying the rate curve. Set `soil_temperature_offset_c` in
`create_gefs_release()` to apply a constant calibrated offset in Celsius.
Development is integrated between six-hour forecasts using the mean endpoint
rate times the interval duration, then summarized as ensemble median and
10th/90th percentiles. Daily air-temperature products continue to use GEFS 2 m
air temperature.

Soil degree-days are accumulated from the same six-hourly 0-0.1 m soil
temperature series using a 5 C base: each interval contributes the mean of
`max(soil_temperature - 5, 0)` at its endpoints times the interval duration in
days. These totals are not capped at 1. Their ensemble median, 10th percentile,
and 90th percentile are selectable map layers and are included in the exported
GeoTIFF mapping layers.

To add the development layers to the primary CPC map at
`output/forecast_map.html`, point `GEFS_PRODUCT_MANIFEST` at a GEFS run's
`products/product_manifest.csv` and render `R/create_forecast_map.Rmd`. The
7- and 16-day median and percentile layers are added as selectable overlays and
are hidden initially. The GEFS-only map remains available at
`output/gefs/forecast_map.html`.

Change bounds, timezone, thresholds, locations, members, or forecast hours by
calling `create_gefs_release()` directly after sourcing `R/gefs_forecast.R`.
NOMADS generally retains only recent runs and can be temporarily unavailable.
The cached GRIB2 files should therefore be retained for operational continuity;
long-term retrospective work should use the NOAA archive or public GEFS cloud
bucket.
