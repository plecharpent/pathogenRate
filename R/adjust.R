#' @keywords internal
#'
#'
adjust_related2_temperature <- function(
  temperature,
  t_min,
  t_opt_min,
  t_opt_max,
  t_max,
  y_max = 1
) {
  # Initialization of output vector
  value <- vector("numeric", length(temperature))

  # For temperatures below t_opt_min and above t_min
  indices <- (t_min <= temperature) & (temperature < t_opt_min)
  value[indices] <-
    ((temperature[indices] - t_min) / (t_opt_min - t_min)) * y_max
  # For temperatures above t_opt_max and below t_max
  indices <- (t_opt_max <= temperature) & (temperature < t_max)
  value[indices] <-
    ((t_max - temperature[indices]) / (t_max - t_opt_max)) * y_max

  # For optimal temperatures between t_opt_min and t_opt_max
  indices <- (t_opt_min <= temperature) & (temperature < t_opt_max)
  value[indices] <- y_max

  value
}

#' @keywords internal
#'
adjust_related2_humidity <- function(
  value,
  relative_humidity_duration,
  a,
  b,
  c = 0
) {
  if (length(value) != length(relative_humidity_duration)) {
    stop(paste0(
      "The length of 'incoming_infection' and",
      "'relative_humidity_duration' must be the same."
    ))
  }
  value * (1 - exp(-(a * (relative_humidity_duration - c))^b))
}
