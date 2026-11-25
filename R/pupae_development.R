# Bounded sigmoid approximation of daily pupal development from soil temperature.
# Shape parameters are calibrated to half-rate at 22.5 C and 0.14/day at 28 C.
pupal_development_rate <- function(temp_c) {
    if (!is.numeric(temp_c)) {
        stop("`temp_c` must be a numeric vector, matrix, or array.", call. = FALSE)
    }
    if (any(!is.finite(temp_c) & !is.na(temp_c))) {
        stop("`temp_c` must contain finite values or NA.", call. = FALSE)
    }

    scaled_temp <- pmin(1, pmax(0, (temp_c - 5) / 40))
    result <- 0.17 * stats::pbeta(
        scaled_temp, shape1 = 5.209160, shape2 = 6.604653
    )
    result[is.na(temp_c)] <- NA_real_
    if (!is.null(dim(temp_c))) {
        dim(result) <- dim(temp_c)
        dimnames(result) <- dimnames(temp_c)
    }
    result
}