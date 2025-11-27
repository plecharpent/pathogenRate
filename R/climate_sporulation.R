## Title: Microclimate rate of sporulation model
## Authors: Marie LAUNAY (author, developer, email: mlaunay@avignon.inra.fr),
##          Julie CAUBEL (contributor, email:jcaubel@avignon.inra.fr),
##          Gaetan BOURGEOIS (contributor, email:Gaetan.Bourgeois@AGR.GC.CA)
## Institutions: Unit Agroclim, INRAE Avignon, France
## Description: Calculation of sporulation rate of fungal pathogens
## Citation: Caubel, J., Launay, M., Ripoche, D., Gouache, D., Buis, S., Huard, F., . . . Bancal, M. O. (2017).
##          Climate change effects on leaf rust of wheat: Implementing a coupled crop-disease model in a
##          French regional application. European Journal of Agronomy, 90, 53-66. doi:10.1016/j.eja.2017.07.004
## Development period: September 2010 to May 2011
## Version: 1.0
## Tag date: 26/08/25
## Maintainer:Agroclim

## This program needs 2 input variables:
## - temp is the air (or within the canopy) average temperature during the daily leaf wetness period (?C)
## - RH relative humidity in the air (or within the canopy); in fact the number of daily hours above a given threshold (seuil_RH parameter) RH_duraction
## As well as 7 parameters:
## - Tmin, Topt1, Top2 et Tmax: respectively, the minimum, first optimum, second optimum and maximum temperatures for sporulation
## - seuil_RH: threshold of hourly relative humidity above which the model count the daily hours of sufficient moisture for sporulation
## - A: intrinsic rate of increase
## - B: portion of the period of RH duration during which the response decelerates
## - C: minimal RH duration above a given threshold that is necessary for sporulation

#' Microclimate rate of sporulation model
#'
#' This function calculates the rate of sporulation of fungal pathogens
#' based on temperature and relative humidity duration.
#'
#' @param temperature Numeric vector. Average temperature during the
#' daily leaf wetness period.
#' @param relative_humidity_duration Numeric vector. Number of daily hours
#' above a given threshold RH_duration.
#' @param t_min Numeric. Minimum temperature for sporulation.
#' @param t_opt_min Numeric. Lower boundary of optimum temperature for sporulation
#' @param t_opt_max Numeric. Upper boundary of optimum temperature for sporulation
#' @param t_max Numeric. Maximum temperature for sporulation.
#' @param a Numeric. Intrinsic rate of increase.
#' @param b Numeric. Portion of the period of RH duration during which
#' the response decelerates.
#' @param c Numeric. Minimal relative humidity duration above a given threshold
#' that is necessary for sporulation.

#'
#' @return Numeric vector. Calculated rate of sporulation.
#'
#' @examples
#' \dontrun{
#' # For a constant relative humidity duration of 10 hours
#' climate_sporulation(
#' temperature = seq(0, 35, by = 1),
#' relative_humidity_duration = 10,
#' t_min = 5,
#' t_opt_min = 15,
#' t_opt_max = 25,
#' t_max = 30,
#' a = 0.2,
#' b = 1.5,
#' c = 4
#' )
#'
#' # For a varying relative humidity duration from 1 to 36 hours
#' climate_sporulation(
#' temperature = seq(0, 35, by = 1),
#' relative_humidity_duration = 1:36,
#' t_min = 5,
#' t_opt_min = 15,
#' t_opt_max = 25,
#' t_max = 30,
#' a = 0.2,
#' b = 1.5,
#' c = 4
#' )
#' }
#'
#' @export
#'

climate_sporulation <- function(
  temperature,
  relative_humidity_duration,
  t_min,
  t_opt_min,
  t_opt_max,
  t_max,
  a,
  b,
  c
) {
  # Checking temperature and relative_humidity dimension
  if (length(relative_humidity_duration) != length(temperature)) {
    stop(paste0(
      "The length of 'temperature' and 'relative_humidity_duration'",
      "must be the same."
    ))
  }
  # Calculation of sporulation according to temperature
  sporulation <- adjust_related2_temperature(
    temperature,
    t_min,
    t_opt_min,
    t_opt_max,
    t_max,
    1
  )

  # Calculation of sporulation according to humidity duration
  # for relative_humidity_duration > c
  sporulation[relative_humidity_duration > c] <-
    adjust_related2_humidity(
      sporulation[relative_humidity_duration > c],
      relative_humidity_duration[relative_humidity_duration > c],
      a,
      b,
      c
    )

  sporulation
}

# @keyword internal
# sporulation_related2_humidity <- function(
#   sporulation,
#   a,
#   b,
#   c,
#   relative_humidity_duration
# ) {
#   sporulation * (1 - exp(-(a * (relative_humidity_duration - c))^b))
# }
