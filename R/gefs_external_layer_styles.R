.gefs_style_external_dates <- function(attributes, style) {
  field <- style$field
  if (!is.character(field) || length(field) != 1L || is.na(field) ||
      !field %in% names(attributes)) {
    stop("Date style `field` must name an attribute in the external layer.",
         call. = FALSE)
  }
  if (!is.numeric(style$breaks_days) || !length(style$breaks_days) ||
      any(!is.finite(style$breaks_days)) || any(style$breaks_days < 0) ||
      is.unsorted(style$breaks_days, strictly = TRUE)) {
    stop("Date style `breaks_days` must be increasing non-negative numbers.",
         call. = FALSE)
  }
  group_count <- length(style$breaks_days) + 1L
  if (!is.character(style$labels) || length(style$labels) != group_count ||
      anyNA(style$labels) || any(!nzchar(style$labels))) {
    stop("Date style `labels` must provide one label per age group.",
         call. = FALSE)
  }
  if (!is.character(style$colors) || length(style$colors) != group_count ||
      anyNA(style$colors) || any(!nzchar(style$colors))) {
    stop("Date style `colors` must provide one color per age group.",
         call. = FALSE)
  }

  reference_date <- style$reference_date
  if (is.null(reference_date)) reference_date <- Sys.Date()
  reference_date <- as.Date(reference_date)
  if (length(reference_date) != 1L || is.na(reference_date)) {
    stop("Date style `reference_date` must be one valid date.", call. = FALSE)
  }

  values <- attributes[[field]]
  if (inherits(values, c("Date", "POSIXt"))) {
    dates <- as.Date(values)
  } else if (is.character(values) || is.factor(values)) {
    dates <- suppressWarnings(as.Date(as.character(values)))
  } else {
    stop("Date style field '" , field, "' must contain dates or date strings.",
         call. = FALSE)
  }
  invalid_dates <- !is.na(values) & is.na(dates)
  if (any(invalid_dates)) {
    stop("Date style field '" , field, "' contains values that are not dates.",
         call. = FALSE)
  }

  age_days <- as.numeric(reference_date - dates)
  age_days <- pmax(age_days, 0)
  group <- cut(
    age_days,
    breaks = c(-Inf, style$breaks_days, Inf),
    labels = style$labels,
    right = TRUE
  )
  colors <- unname(style$colors[match(as.character(group), style$labels)])
  missing_dates <- is.na(dates)
  missing_color <- style$missing_color
  if (is.null(missing_color)) missing_color <- "#808080"
  colors[missing_dates] <- missing_color

  legend_colors <- style$colors
  legend_labels <- style$labels
  if (any(missing_dates)) {
    legend_colors <- c(legend_colors, missing_color)
    legend_labels <- c(legend_labels, "Date unavailable")
  }
  list(
    color = colors,
    fill_color = colors,
    legend = list(
      colors = unname(legend_colors), labels = legend_labels,
      title = if (is.null(style$title)) "Case age" else style$title,
      position = if (is.null(style$legend_position)) {
        "bottomleft"
      } else {
        style$legend_position
      }
    )
  )
}

.gefs_style_external_layer <- function(attributes, style) {
  if (!is.list(style) || is.null(style$type)) {
    stop("External layer `style` must name a style type.", call. = FALSE)
  }
  switch(
    style$type,
    date_groups = .gefs_style_external_dates(attributes, style),
    stop("Unsupported external layer style type: ", style$type, call. = FALSE)
  )
}