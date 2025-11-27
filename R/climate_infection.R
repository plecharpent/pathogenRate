## Title: maximum_infection_from_humidity model
## Authors: Marie LAUNAY (author, developer, email: mlaunay@avignon.inra.fr),
##          Julie CAUBEL (contributor, email:jcaubel@avignon.inra.fr),
##          Gaetan BOURGEOIS (contributor, email:Gaetan.Bourgeois@AGR.GC.CA)
## Institutions: Unité Agroclim, INRA (Institut National de la Recherche Agronomique) Avignon, France
## Description: Calculation of infection efficiency of fungal pathogens
## Citation: Launay M., Caubel J., Bourgeois G., Huard F., Garcia de Cortazar-Atauri I., Bancal MO., Brisson N., 2014.
##           Climatic indicators for crop infection risk: Application to climate change impacts on five major
##           fungal diseases in Northern France (Agriculture, Ecosystems and Environment, under review).
## Development period: September 2010 to May 2011
## Version: 1.0
## Tag date: 22/05/14
## URL: https://www6.paca.inra.fr/agroclim
## Maintainer:Agroclim

## This program is a simple generic infection function providing daily infection efficiency values
## (defined as the ratio of lesions to spores applied) for fungal pathogens.
## It needs 2 input variables:
## - temp is the air (or within the canopy) average temperature during the daily leaf wetness period (?C)
## - swd is the daily leaf wetness duration (hour) which is defined as the length of time free water (regardless of origin) remains on leaves.
## As well as 7 parameters:
## - Ymax: maximum infection efficiency for optimal conditions of temperature and moisture
## - Tmin, Topt1, Top2 et Tmax: respectively, the minimum, first optimum, second optimum and maximum temperatures for infection
## - A: intrinsic rate of increase
## - B: portion of the period of wetness during which the response decelerates

#' Climatic infection model depending on temperature and
#' relative humidity duration
#'
#' This function calculates the infection efficiency of fungal
#' pathogens based on temperature and relative humidity duration.
#'
#'
#' @param temperature Numeric vector. Average temperature during
#' the daily leaf wetness period (degree C).
#' @param relative_humidity_duration Numeric vector. Daily leaf wetness
#' duration (hours).
#' @param t_min Numeric. Minimum temperature for infection.
#' @param t_opt_min Numeric. Lower boundary of optimum temperature for infection
#' @param t_opt_max Numeric. Upper boundary of optimum temperature for infection
#' @param t_max Numeric. Maximum temperature for infection.
#' @param a Numeric. Intrinsic rate of increase.
#' @param b Numeric. Portion of the period of wetness during
#' which the response decelerates.
#' @param y_max Numeric. Maximum infection efficiency for optimal
#' conditions of temperature and moisture.
#'
#' @return A numeric vector representing the infection efficiency values.
#'
#' @examples
#'
#' \dontrun{
#' # For 5 temperatures and relative humidity durations
#' climate_infection(c(10,20,28,15,5),c(5,10,15,20,25),5,15,25,30,0.1,1.5,1)
#'
#' # For a sequence of temperatures with a constant relative humidity duration
#' climate_infection(seq(0,35,by=0.1),20, 5,15,25,30,0.1,1.5,1)
#' }
#'
#' @export
#'
climate_infection <- function(
  temperature,
  relative_humidity_duration,
  t_min,
  t_opt_min,
  t_opt_max,
  t_max,
  a,
  b,
  y_max
) {
  # Relative_humidity_duration can be a single value or a vector
  if (length(relative_humidity_duration) != length(temperature)) {
    stop(paste0(
      "The length of 'temperature' and 'relative_humidity_duration'",
      "must be the same."
    ))
  }

  # Maximum infection calulation depending on temperature
  infection <- adjust_related2_temperature(
    temperature,
    t_min,
    t_opt_min,
    t_opt_max,
    t_max,
    y_max
  )

  # Infection calulation depending on temperature and
  # relative humidity duration
  infection <- adjust_related2_humidity(
    infection,
    relative_humidity_duration,
    a,
    b
  )

  infection
}

# #' @keywords internal
# infection_related2_humidity <- function(
#   infection,
#   a,
#   b,
#   relative_humidity_duration
# ) {
#   if (length(infection) != length(relative_humidity_duration)) {
#     stop(paste0(
#       "The length of 'incoming_infection' and",
#       "'relative_humidity_duration' must be the same."
#     ))
#   }

#   infection * (1 - exp(-(a * relative_humidity_duration)^b))
# }
