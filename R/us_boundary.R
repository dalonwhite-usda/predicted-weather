.us_state_borders <- function() {
  if (!requireNamespace("maps", quietly = TRUE)) {
    stop("Install required package(s): maps.", call. = FALSE)
  }
  borders <- maps::map("state", plot = FALSE, fill = FALSE)
  list(x = as.numeric(unlist(borders$x)), y = as.numeric(unlist(borders$y)))
}
