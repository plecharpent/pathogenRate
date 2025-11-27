## Title: ClimInfeR model
## Authors: Marie LAUNAY (author, developer, email: mlaunay@avignon.inra.fr),
##          Julie CAUBEL (contributor, email:jcaubel@avignon.inra.fr),
##          Gaetan BOURGEOIS (contributor, email:Gaetan.Bourgeois@AGR.GC.CA)
## Institutions: Unit? Agroclim, INRA (Institut National de la Recherche Agronomique) Avignon, France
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

ClimInfeR <- function(par, temp, swd) {
  Tmin <- par[1]
  Topt1 <- par[2]
  Topt2 <- par[3]
  Tmax <- par[4]
  A <- par[5]
  B <- par[6]
  Ymax <- par[7]

  # initialisation des valeurs de asymptote ? 0 et infec.e ? 0

  asymptote <- c(rep(0.0, length(temp)))
  infec <- c(rep(0.0, length(temp)))

  # calcul des valeurs de asymptote en fonction des valeurs de temp

  for (i in 1:length(temp)) {
    if ((Tmin <= temp[i]) & (temp[i] < Topt1)) {
      asymptote[i] <- ((temp[i] - Tmin) / (Topt1 - Tmin)) * Ymax
    }
    if ((Topt1 <= temp[i]) & (temp[i] < Topt2)) {
      asymptote[i] <- Ymax
    }
    if ((Topt2 <= temp[i]) & (temp[i] < Tmax)) {
      asymptote[i] <- ((Tmax - temp[i]) / (Tmax - Topt2)) * Ymax
    }
  }

  # calcul des valeurs simulees de taux d infection, infection.mod, en fonction de asymptote (qui varie selon la temperature temp) et de swd (duree d'humectation)

  for (i in 1:length(temp)) {
    infec[i] <- asymptote[i] * (1 - exp(-(A * swd[i])^B))
  }

  infec
}
