# Title: Leaf N content rate of sporulation model
# Authors: Marie LAUNAY (author, developer, email: mlaunay@avignon.inra.fr),
#          Julie CAUBEL (contributor, email:jcaubel@avignon.inra.fr),
#          Gaetan BOURGEOIS (contributor, email:Gaetan.Bourgeois@AGR.GC.CA)
# Institutions: Unit Agroclim, INRAE Avignon, France
# Description: Calculation of sporulation rate of fungal pathogens
# Citation:
#         Caubel, J., Launay, M., Ripoche, D., Gouache, D., Buis, S.,
#         Huard, F., . . . Bancal, M. O. (2017).
#         Climate change effects on leaf rust of wheat: Implementing a coupled
#         crop-disease model in a French regional application.
#         European Journal of Agronomy, 90, 53-66. doi:10.1016/j.eja.2017.07.004
# Development period: September 2010 to May 2011
# Version: 1.0
# Tag date: 26/08/25
# Maintainer:Agroclim

#' Leaf N content rate of sporulation model
#' This function calculates the rate of sporulation of fungal
#' pathogens based on leaf nitrogen content.
#'
#' @param n_leaf_threshold Numeric. Threshold of leaf nitrogen content
#' (percentage of dry matter) above which the sporulation rate is maximal (1).
#' @param n_leaf Numeric vector. Leaf nitrogen content
#' (percentage of dry matter).
#' @return Numeric vector. Calculated rate of sporulation.
#'
#' @examples
#' \dontrun{
#' # For a leaf nitrogen content threshold of 3.5%
#' n_leaf_sporulation(
#' n_leaf_threshold = 3.5,
#' n_leaf = seq(1, 5, by = 0.1)
#' )
#' }
#'
#' @export
#'
n_leaf_sporulation <- function(n_leaf_threshold, n_leaf) {
  # Initialization of maximum sporulation rate values (1)
  leaf_sporulation <- rep(1, length(n_leaf))

  # Replacing the for loop by vectorized code for speed improvement
  leaf_sporulation[n_leaf < n_leaf_threshold] <-
    (1 / n_leaf_threshold) * n_leaf[n_leaf < n_leaf_threshold]

  leaf_sporulation
}
