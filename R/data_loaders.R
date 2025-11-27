#' Load combination of parameters for infection simulations
#' @return A tibble containing the combination of parameters for
#' infection simulations
#'
#' @export
#'
#' @examples
#' get_infection_par_combination()
#'
load_parameter_combinations <- function() {
  get_data(
    "combi_parametres_infection.csv"
  )
}

#' Load infection simulation results
#' @return A tibble containing the results of infection simulations
#'
#' @export
#'
#' @examples
#' get_infection_results()
#'
load_infection_data <- function() {
  get_data(
    "resultats_infection.csv"
  )
}

#' Load data from the package's extdata folder
#' @param file_name Name of the file to load
#' @param sep Separator used in the file (default is comma)
#' @return A tibble containing the data from the specified file
#'
#' @keywords internal
#'
#' @examples
#'
#' get_data("combi_parametres_infection.csv")
#'
get_data <- function(file_name, sep = ",") {
  file_path <- system.file(
    "extdata",
    file_name,
    package = "pathogenRate"
  )
  tibble::as_tibble(read.csv(
    file_path,
    header = TRUE,
    sep = sep,
    stringsAsFactors = FALSE
  ))
}
