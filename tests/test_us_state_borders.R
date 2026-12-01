source("R/us_boundary.R")

state_borders <- .us_state_borders()
stopifnot(
  length(state_borders$x) > 10000L,
  length(state_borders$x) == length(state_borders$y),
  is.numeric(state_borders$x),
  is.numeric(state_borders$y),
  anyNA(state_borders$x),
  anyNA(state_borders$y)
)

cat("US state border layer passed\n")