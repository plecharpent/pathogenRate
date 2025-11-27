## Title: Potential rate of sporulation model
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
## Tag date: 27/08/25
## Maintainer:Agroclim

#' @title Potential rate of sporulation model
#' @description This function calculates the potential rate of sporulation
#' of fungal pathogens based on a logistic growth model.
#' @param rverhulst Numeric. The intrinsic growth rate of the pathogen population.
#' @param kverhulst Numeric. The carrying capacity coefficient related to the leaf area index (LAI).
#' @param lesion_surface Numeric. The surface area of a lesion.
#' @param init_population_size Numeric. The initial size of the pathogen population.
#' @param lai Numeric. The leaf area index (LAI), assumed to be constant.
#' @param duration Integer. The duration (in days) for which the calculation is performed.
#'
#' @return A numeric vector representing the potential rate of sporulation for each day.
#'
#' @examples
#' \dontrun{
#' # usage of the potential_sporulation function
#' potential_sporulation(
#'  rverhulst = 0.1,
#'  kverhulst = 100,
#'  lesion_surface = 0.5,
#'  init_population_size = 10,
#'  lai = 3,
#'  duration = 30
#'  )
#' }
#'
#' @export
#'

potential_sporulation <- function(
  rverhulst,
  kverhulst,
  lesion_surface,
  init_population_size,
  lai,
  duration
) {
  # initialisation
  potential_sporul <- vector("numeric", duration)
  #population_size <- potential_sporul

  population_size <- vector("numeric", duration)

  # Calculation of potential sporulation dynamics
  for (i in 1:duration) {
    if (i == 1) {
      prev_population_size <- init_population_size
    } else {
      prev_population_size <- population_size[i - 1]
    }

    infectious_surface <- prev_population_size * lesion_surface
    # Calculating population size for each day from previous day
    population_size[i] <- pop_size(
      prev_population_size,
      kverhulst * lai,
      rverhulst
    )

    potential_sporul[i] <- population_size[i] / infectious_surface
  }

  # TODO: why calculating potential sporul and it is
  # not the value returned by the original function
  # to be removed if it is useless !
  #potential_sporul
  population_size
}

#' @keywords internal
#'
pop_size <- function(prev_pop_size, klai, rverhulst) {
  prev_pop_size +
    rverhulst * prev_pop_size * (klai - prev_pop_size) / klai
}
