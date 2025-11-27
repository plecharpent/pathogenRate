#' Calculate sporulation rate based on lesion age
#'
#' This function computes the sporulation rate of a pathogen based on the age
#' of lesions. The sporulation rate increases linearly up to an optimum lesion
#' age and then decreases linearly.
#' @param optimum_age A numeric value representing the optimum lesion age
#' for maximum sporulation rate (between 0 and 1).
#' @param lesion_age A numeric vector representing the relative value
#' of lesion ages (between 0 and 1).
#' @return A numeric vector representing the sporulation rates corresponding
#'  to the input lesion ages.
#'
#'  @examples
#'  # Example usage of the sporulation_age function
#'  lesion_age <- seq(0, 1, by = 0.05)
#'  optimum_age <- 0.5
#'  sporulation_rates <- sporulation_age(optimum_age, lesion_age)
#'
#'  @export
#'
sporulation_age <- function(optimum_age, lesion_age) {
  # testing inputs
  if (!is.numeric(optimum_age) || length(optimum_age) != 1) {
    stop("optimum_age must be a single numeric value.")
  }
  # initialize output vector
  sporul_age <- vector("numeric", length(lesion_age))

  # for (i in 1:length(lesion_age)) {
  #   if (lesion_age[i] <= optimum_age) {
  #     sporul_age[i] = (1 / optimum_age) * lesion_age[i]
  #   }
  #   if (lesion_age[i] > optimum_age) {
  #     sporul_age[i] = -1 /
  #       (45 - optimum_age) *
  #       lesion_age[i] +
  #       45 / (45 - optimum_age)
  #   }
  # }

  # Vectorized version
  # Below optimum age
  sporul_age[lesion_age <= optimum_age] <-
    (1 / optimum_age) * lesion_age[lesion_age <= optimum_age]
  # Above optimum age
  sporul_age[lesion_age > optimum_age] <-
    -1 /
    (1 - optimum_age) *
    lesion_age[lesion_age > optimum_age] +
    1 / (1 - optimum_age)

  sporul_age
}
