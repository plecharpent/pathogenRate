## Title: Latency duration model
## Authors: Marie LAUNAY (author, developer, email: mlaunay@avignon.inra.fr),
##          Julie CAUBEL (contributor, email:jcaubel@avignon.inra.fr),
## Institutions: Unit Agroclim, INRAE Avignon, France
## Description: Calculation of the latency duration of fungal pathogens
## Citation: Caubel, J., Launay, M., Ripoche, D., Gouache, D., Buis, S., Huard, F., . . . Bancal, M. O. (2017).
##          Climate change effects on leaf rust of wheat: Implementing a coupled crop-disease model in a
##          French regional application. European Journal of Agronomy, 90, 53-66. doi:10.1016/j.eja.2017.07.004
## Development period: September 2010 to May 2011
## Version: 1.0
## Tag date: 02/11/25
## Maintainer:Agroclim

## Le nombre de lésions sporulantes nbind (5,k) est calculé en fonction du nb d’infections latentes nbind (4,k),
# du taux d’avancement journalier de la latence taux_LP et du taux de mortalité des infections latentes en fonction
# de la sénescence naturelle de la plante (senescence journalière dltaisen/lai).
## taux_LP dépend soit de la température seule (code_lat=1), soit de la température et de l’humidité (code_lat=2).
## L’effet de la température sur taux_LP est pris en compte par une fonction beta (latency_from_temperature) telle que l’inverse de
# la durée de latence diminue en-deçà et au-delà d’une température optimale Tlat_opt à laquelle l’inverse
# de la durée de latence est maximal (1/lat_min, [0-1]).
## L’effet de l’humidité joue sur la durée de latence minimale à la température optimale (lat_opt)
## taux_LP est sommé tous les jours pour une cohorte donnée, et lorsque sa valeur atteint 1,
# les idividus de la cohorte passent de l’état «infection latente» à l’état «lésion sporulante» (dans patho_boucle_journaliere.f90).

## This program needs 2 input variables:
## - temperature is the daily air (or within the canopy) average temperature during the latency period
## - relative_humidity is the daily relative humidity
##
## As well as 8 parameters:
## - codelat: if codelat=1 the parameter latency_min is used,
##            if codelat=2 the variable latency_min is calculated according to the relative_humidity,
##            and parameters h_min_latency_max, h_max_latency_min and latency_min
## - t_min, t_opt et t_max: respectively, the minimum, optimum, and maximum temperatures for latency
## - h_min_latency_max and h_max_latency_min: minimum and maximum relative humidities,
##   respectively below which the latency duration is maximal and above which the latency duration is optimal (minimal)
## - latency_max: maximal latency duration below the relative_humidity threshold h_min_latency_max
## - latency_min: minimum latency duration at optimal temperature (if codelat=1)
##           or minimum latency duration above a relative_humidity threshold h_max_latency_min

#' Latency duration model
#'
#' This function calculates the latency duration of fungal pathogens
#' based on temperature and relative humidity duration.
#'
#' @param temperature Numeric vector. Average temperature during the
#' daily leaf wetness period.
#' @param relative_humidity_duration Numeric vector. Number of daily hours
#' above a given threshold RH_duration.
#' @param t_min Numeric. Minimum temperature for latency.
#' @param t_opt Numeric. Optimum temperature for latency
#' @param t_max Numeric. Maximum temperature for latency.
#' @param h_max_latency_min Numeric. Maximal relative humidity for minimal
#' latency duration
#' @param h_min_latency_max Numeric. Minimal relative humidity for maximal
#' latency duration
#' @param latency_max Numeric. Maximal latency duration below the
#' relative_humidity threshold h_min_latency_max
#' @param latency_min Numeric. Minimal latency duration above a
#' relative_humidity threshold h_max_latency_min
#'
#'
#' @export
#'
latency_duration = function(
  temperature,
  relative_humidity,
  t_min,
  t_opt,
  t_max,
  h_max_latency_min,
  h_min_latency_max,
  latency_max,
  latency_min
) {
  # Checking temperature and relative_humidity dimension
  if (length(temperature) != length(relative_humidity)) {
    stop(paste0(
      "The length of 'temperature' and 'relative_humidity'",
      "must be the same."
    ))
  }

  # Calculation of the optimal latency duration latency_from_humidity
  latency_from_humidity <- latency_related2_humidity(
    relative_humidity,
    h_max_latency_min,
    h_min_latency_max,
    latency_max,
    latency_min
  )

  # Calculation of the optimal duration latency latency_from_temperature
  latency_from_temperature <- latency_related2_temperature(
    temperature,
    t_min,
    t_opt,
    t_max
  )

  # Calculation of the actual progression of latency period the day i
  latency_progress_rate = latency_from_temperature / latency_from_humidity

  # return: a list of latency related to temperature, to humidity
  # and the ratio of the 2
  list(
    latency_from_temperature = latency_from_temperature,
    latency_from_humidity = latency_from_humidity,
    latency_progress_rate = latency_progress_rate
  )
}


#' @keywords internal
latency_related2_humidity <- function(
  relative_humidity,
  h_max_latency_min,
  h_min_latency_max,
  latency_max,
  latency_min
) {
  # Initialization of output vector with latency_min
  # default value
  # which corresponds to the case
  # relative_humidity >= h_max_latency_min
  latency_from_humidity <- rep(latency_min, length(relative_humidity))

  # Calculation of relative_humidity values indices
  # below for max latency h_min_latency_max
  # for setting values to latency_max
  lat_idx <- (relative_humidity >= 0) &
    (relative_humidity < h_min_latency_max)

  latency_from_humidity[lat_idx] <- latency_max

  # Calculation of relative_humidity values indices
  # between h_min_latency_max and h_max_latency_min
  # for calculating latency
  lat_idx <- (relative_humidity >= h_min_latency_max) &
    (relative_humidity < h_max_latency_min)

  alpha = (latency_max - latency_min) /
    (h_min_latency_max - h_max_latency_min)

  latency_from_humidity[lat_idx] <- alpha *
    relative_humidity[lat_idx] +
    latency_min -
    alpha * h_max_latency_min

  latency_from_humidity
}

#' @keywords internal
latency_related2_temperature <- function(
  temperature,
  t_min,
  t_opt,
  t_max
) {
  # Initialization of output vector to 0
  # Taking into account temperature below t_min and above
  # t_max
  latency_from_temperature <- vector("numeric", length(temperature))

  # Calculation of relative_humidity values indices
  # below for max latency h_min_latency_max
  # for setting values to latency_max
  lat_idx <- (temperature >= t_min) & (temperature < t_max)

  x1 = (t_max - t_opt) / (t_opt - t_min)
  x2 = ((temperature - t_min) / (t_opt - t_min))
  x3 = ((t_max - temperature) / (t_max - t_opt))

  latency_from_temperature[lat_idx] <- x2[lat_idx] * (x3[lat_idx]**x1)

  latency_from_temperature
}
