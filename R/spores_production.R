## Title: Actual number of spores as computed by the sporulation model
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
## Tag date: 04/09/25
## Maintainer:Agroclim

# calcul du nb de spores produites effectivement:
# nb potentiel de spores * taux lié à l'âge *
# taux lié à N * taux lié au microclimat

#' Actual number of spores as computed by the sporulation model
#' @param rverhulst Growth rate parameter of the Verhulst equation
#' @param kverhulst Carrying capacity parameter of the Verhulst equation
#' @param surf_lesion Lesion surface (cm²)
#' @param prev_pop_size Previous population size (number of spores)
#' @param lai Leaf Area Index
#' @param duration Duration of the simulation (days)
#' @param n_leaf Nitrogen content in the leaf
#' @param qn_feuille Optimal nitrogen content in the leaf
#' @param optimum_age Optimum age for sporulation (days)
#' @param lesion_age Relative value of the lesion age (between 0 and 1)
#' @param t_min Minimum temperature for sporulation
#' @param t_opt_min Lower optimum temperature for sporulation
#' @param t_opt_max Upper optimum temperature for sporulation
#' @param t_max Maximum temperature for sporulation (°C)
#' @param a Parameter 'a' of the temperature response function
#' @param b Parameter 'b' of the temperature response function
#' @param c Parameter 'c' of the temperature response function
#' @param temperature Daily mean temperature
#' @param rel_humidity_duration Duration of relative humidity favorable
#' to sporulation (hours)
#'
#' @return A tibble containing:
#' \item{day}{Day of the simulation}
#' \item{potential.spore.number}{Potential number of spores produced}
#' \item{spore.rate.age}{Sporulation rate related to lesion age}
#' \item{spore.rate.Nleaf}{Sporulation rate related to nitrogen
#' content in the leaf}
#' \item{spore.rate.miclim}{Sporulation rate related to microclimate conditions}
#' \item{actual.spore.number}{Actual number of spores produced}
#'
#' @examples
#' \dontrun{
#' spores_production(
#'  rverhulst = 0.2,
#'  kverhulst = 1000,
#'  surf_lesion = 5,
#'  prev_pop_size = 100,
#'  lai = 3,
#'  duration = 10,
#'  n_leaf = 2.5,
#'  qn_feuille = 3,
#'  optimum_age = 0.7,
#'  lesion_age = 0.5,
#'  t_min = 10,
#'  t_opt_min = 20,
#'  t_opt_max = 25,
#'  t_max = 30,
#'  a = 0.1,
#'  b = 0.2,
#'  c = 0.3,
#'  temperature = 22,
#'  rel_humidity_duration = 12
#'  )
#'  }
#'
#' @export
#'
spores_production <- function(
  rverhulst,
  kverhulst,
  surf_lesion,
  prev_pop_size,
  lai,
  duration,
  n_leaf,
  qn_feuille,
  optimum_age,
  lesion_age,
  t_min,
  t_opt_min,
  t_opt_max,
  t_max,
  a,
  b,
  c,
  temperature,
  rel_humidity_duration
) {
  # initialisation
  actual_spores_number <- vector("numeric", duration)
  potential_spores_number <- actual_spores_number

  #
  spore_rate_age <- c(rep(sporulation_age(optimum_age, lesion_age), duration))

  # Calculating the different sporulation rates
  # according to nitrogen
  spore_rate_n_leaf <- c(rep(
    n_leaf_sporulation(n_leaf, qn_feuille),
    duration
  ))
  # micro-climate
  spore_rate_miclim <- c(rep(
    climate_sporulation(
      t_min,
      t_opt_min,
      t_opt_max,
      t_max,
      a,
      b,
      c,
      temperature,
      rel_humidity_duration
    ),
    duration
  ))
  # potential number of spores
  potential_spores_number <- potential_sporulation(
    rverhulst,
    kverhulst,
    surf_lesion,
    prev_pop_size,
    lai,
    duration
  )
  # vectorized calculation of the final variable
  # the actual number of spores
  actual_spores_number <-
    potential_spores_number *
    spore_rate_age *
    spore_rate_n_leaf *
    spore_rate_miclim

  results <- tibble::tibble(
    day = 1:duration,
    potential.spore.number = potential_spores_number,
    spore.rate.age = spore_rate_age,
    spore.rate.Nleaf = spore_rate_n_leaf,
    spore.rate.miclim = spore_rate_miclim,
    actual.spore.number = actual_spores_number
  )

  results
}
