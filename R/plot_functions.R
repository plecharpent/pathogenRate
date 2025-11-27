# Fonction pour creer un graphique en fonction des temperatures
####################################################################
creer_graphique_temp <- function(results, parameters, combi_filter) {
  # Extraire les donnees de la combinaison specifiee
  # et des parametres
  data <- results |> dplyr::filter(numero_combi == combi_filter)
  filtered_parameters <- parameters |>
    dplyr::filter(numero_combi == combi_filter)

  # Creer le titre avec les parametres
  titre <- paste0(
    "Tmin=",
    filtered_parameters$Tmin,
    "C, Topt1=",
    filtered_parameters$Topt1,
    "C, ",
    "Topt2=",
    filtered_parameters$Topt2,
    "C, Tmax=",
    filtered_parameters$Tmax,
    "C\n",
    "A=",
    filtered_parameters$A,
    ", B=",
    filtered_parameters$B,
    ", Ymax=",
    filtered_parameters$Ymax
  )

  # Creer le graphique
  ggplot2::ggplot(data, ggplot2::aes(x = temp, y = results)) +
    ggplot2::geom_line(color = "blue", size = 1.2) +
    ggplot2::geom_point(color = "red", size = 2) +
    # Ajouter des lignes verticales pour les temperatures critiques
    ggplot2::geom_vline(
      xintercept = filtered_parameters$Tmin,
      linetype = "dashed",
      color = "green",
      alpha = 0.7
    ) +
    ggplot2::geom_vline(
      xintercept = filtered_parameters$Topt1,
      linetype = "dashed",
      color = "orange",
      alpha = 0.7
    ) +
    ggplot2::geom_vline(
      xintercept = filtered_parameters$Topt2,
      linetype = "dashed",
      color = "orange",
      alpha = 0.7
    ) +
    ggplot2::geom_vline(
      xintercept = filtered_parameters$Tmax,
      linetype = "dashed",
      color = "red",
      alpha = 0.7
    ) +
    ggplot2::labs(
      title = titre,
      x = "Temperature (C)",
      y = "Infection rate",
      caption = "Vertical lines: Tmin (green), Topt1&2 (orange), Tmax (red)"
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      plot.title = ggplot2::element_text(size = 12, hjust = 0.5),
      plot.caption = ggplot2::element_text(size = 10, hjust = 0.5)
    )
}

# Fonction pour creer un graphique en fonction des durees d humectation
#######################################################################
creer_graphique_swd <- function(results, parameters, combi_filter) {
  # Extraire les donnees de la combinaison specifiee
  # et des parametres
  data <- results |> dplyr::filter(numero_combi == combi_filter)
  filtered_parameters <- parameters |>
    dplyr::filter(numero_combi == combi_filter)

  # Creer le titre avec les parametres
  titre <- paste0(
    "Tmin=",
    filtered_parameters$Tmin,
    "C, Topt1=",
    filtered_parameters$Topt1,
    "C, ",
    "Topt2=",
    filtered_parameters$Topt2,
    "C, Tmax=",
    filtered_parameters$Tmax,
    "C\n",
    "A=",
    filtered_parameters$A,
    ", B=",
    filtered_parameters$B,
    ", Ymax=",
    filtered_parameters$Ymax
  )

  # Creer le graphique
  ggplot2::ggplot(data, ggplot2::aes(x = swd, y = results)) +
    ggplot2::geom_line(color = "blue", size = 1.2) +
    ggplot2::geom_point(color = "red", size = 2) +
    ggplot2::labs(
      title = titre,
      x = "Leaf wetness duration (hour)",
      y = "Infection rate"
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      plot.title = ggplot2::element_text(size = 12, hjust = 0.5),
      plot.caption = ggplot2::element_text(size = 10, hjust = 0.5)
    )
}

# Fonction pour creer une surface de reponse en fonction des temperatures et durees d humectation
#################################################################################################
creer_surface <- function(results, parameters, combi_filter) {
  # Extraire les donnees de la combinaison specifiee
  # et des parametres
  data <- results |>
    dplyr::filter(numero_combi == combi_filter) |>
    dplyr::select(temp, swd, results)
  filtered_parameters <- parameters |>
    dplyr::filter(numero_combi == combi_filter)

  # Interpolation avec akima::interp
  interp_res <- with(
    data,
    akima::interp(x = temp, y = swd, z = results, duplicate = "mean")
  )

  # Transformer le resultat en data frame pour ggplot
  interp_df <- expand.grid(
    temp = interp_res$x,
    swd = interp_res$y
  )
  interp_df$results <- as.vector(interp_res$z)

  # Creer le titre avec les parametres
  titre <- paste0(
    "Tmin=",
    filtered_parameters$Tmin,
    "C, Topt1=",
    filtered_parameters$Topt1,
    "C, ",
    "Topt2=",
    filtered_parameters$Topt2,
    "C, Tmax=",
    filtered_parameters$Tmax,
    "C\n",
    "A=",
    filtered_parameters$A,
    ", B=",
    filtered_parameters$B,
    ", Ymax=",
    filtered_parameters$Ymax
  )

  # Creer le graphique
  p <- ggplot2::ggplot(
    interp_df,
    ggplot2::aes(x = temp, y = swd, z = results)
  ) +
    ggplot2::geom_contour_filled() +
    ggplot2::labs(
      title = titre,
      x = "Temperature (C)",
      y = "Leaf wetness duration (hour)",
      fill = "Infection rate"
    ) +
    ggplot2::theme_minimal()

  return(p)
}
