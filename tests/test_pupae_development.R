source("R/pupae_development.R")

test_data <- data.frame(
  soil_temp_c = c(15, 17, 28),
  expected_rate_per_day = c(0.0144445, 0.0279474, 0.1400066)
)
test_data$predicted_rate_per_day <- pupal_development_rate(test_data$soil_temp_c)

stopifnot(
  max(abs(test_data$predicted_rate_per_day - test_data$expected_rate_per_day)) < 1e-5,
  identical(pupal_development_rate(c(5, 45)), c(0, 0.17)),
  abs(pupal_development_rate(22.5) - 0.085) < 1e-4,
  all(diff(pupal_development_rate(seq(5, 45, by = 1))) > 0)
)

print(test_data)
