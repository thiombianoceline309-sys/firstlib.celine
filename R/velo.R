

#' Title Filtre les lignes où la probabilité d'anomalie est manquante
#' @param trajet Data.frame ou tibble contenant au moins la colonne `Probabilité de présence d'anomalies` (numérique ou NA)
#' @returns Un data.frame filtré contenant uniquement les lignes où `Probabilité de présence d'anomalies` est NA
#'
#'
#' @import dplyr
#'
#'
#' @examples
#' library(dplyr)
#' trajet <- tibble(
#'   id = 1:6,
#'   `Probabilité de présence d'anomalies` = c(0.1, NA, 0.9, NA, 0.5, NA)
#' )
#' # Filtrer les lignes où la probabilité d'anomalie est manquante
#' trajet_filtré <- filtre_anomalie(trajet)
#' trajet_filtré
#'
#' @export
filtre_anomalie <- function(trajet){
  trajet |>
    filter(is.na(`Probabilité de présence d'anomalies`))
}

#-------------------------------------------------------------------------

#' Title Compte le nombre total de trajets
#'
#' @param trajet  Data.frame ou tibble contenant au moins une colonne numérique `Total` représentant le nombre de trajets par ligne.
#'
#' @returns Un nombre entier  correspondant à la somme de la colonne `Total`.
#'
#'
#'@import dplyr
#'
#' @examples
#' library(dplyr)
#' trajet <- tibble(
#'   Total = c(10, 25, 5, 30)
#' )
#' compter_nombre_trajets(trajet)
#' @export
compter_nombre_trajets <- function(trajet){
  trajet |>
    pull(Total) |>
    sum()
}

#-------------------------------------------------------------------------


#' Title Compter le nombre de boucles distinctes
#'
#' @param trajet Data.frame ou tibble contenant au moins la colonne `Numéro de boucle` (entier ou facteur) qui identifie chaque boucle.
#'
#' @returns Un nombre entier représentant le nombre de valeurs distinctes de `Numéro de boucle` dans le jeu de données.
#' @import dplyr
#'
#' @examples
#' library(dplyr)
#' trajet <- tibble(
#'   `Numéro de boucle` = c(1, 2, 2, 3, 1, 4)
#' )
#' compter_nombre_boucle(trajet)
#'
#' @export
compter_nombre_boucle <- function(trajet){
  trajet |>
    pull(`Numéro de boucle`) |>
    n_distinct()
}

# -------------------------------------------------------------------------


#'  Trouver le trajet ayant le nombre total maximal de trajets
#'
#' @param trajet   Data.frame ou tibble contenant au moins les colonnes
#'   `Total`, `Boucle de comptage` et `Jour`, où `Total` représente
#'   le nombre de trajets par ligne.
#'
#' @return         Un data.frame avec une seule ligne contenant la `Boucle de comptage`, le `Jour` et le `Total` correspondant au
#'   trajet ayant la valeur maximale de `Total`.
#'
#' @examples
#' library(dplyr)
#' trajet <- tibble(
#'   `Boucle de comptage` = c("A", "B", "A"),
#'   Jour = c("2025‑03‑01", "2025‑03‑01", "2025‑03‑02"),
#'   Total = c(10, 25, 20)
#' )
#' trouver_trajet_max(trajet)
#'
#'
#' @import dplyr
#'
#' @export
trouver_trajet_max <- function(trajet){
  trajet |>
    slice_max(Total) |>
    select(`Boucle de comptage`, Jour, Total)
}

#----------------------------------------------------------------------

#' Calculer la distribution hebdomadaire des trajets par jour
#'
#' @param trajet   Data.frame ou tibble contenant au moins les colonnes
#'   `Jour de la semaine` (jour de la semaine, facteur ou caractère)
#'   et `Total` (nombre de trajets par ligne).
#'
#' @return         Un data.frame avec deux colonnes :
#'   `Jour de la semaine` et `trajets`, donnant le nombre total de
#'   trajets par jour, trié par ordre décroissant.
#'
#'@import dplyr
#'
#' @examples
#' library(dplyr)
#' trajet <- tibble(
#'   `Jour de la semaine` = c("lundi", "mardi", "lundi", "mardi"),
#'   Total = c(10, 25, 15, 10)
#' )
#' calcul_distribution_semaine(trajet)
#'
#' @export
calcul_distribution_semaine <- function(trajet){
  trajet |>
    dplyr::count(`Jour de la semaine`, wt = Total, sort = TRUE, name = "trajets")
}


#--------------------------------------------------------------


#' Tracer la distribution hebdomadaire des trajets par jour
#'
#' @param trajet   Data.frame ou tibble contenant au moins
#'   `Jour de la semaine`, `Total` et éventuellement
#'   `Probabilité de présence d'anomalies`.
#'
#' @return         Un objet ggplot représentant un histogramme
#'   du nombre de trajets par jour de la semaine, après
#'   filtrage des anomalies et regroupement.
#'
#'  @examples
#' library(dplyr)
#' trajet <- tibble(
#'   `Jour de la semaine` = c("1", "1", "2", "2", "3"),
#'   `Probabilité de présence d'anomalies` = c(NA, 0.1, NA, 0.9, NA),
#'   Total = c(10, 15, 20, 25, 30)
#' )
#' plot_distribution_semaine(trajet)
#'
#'
#' @import dplyr
#'
#' @import forcats
#'
#' @import ggplot2
#'
#' @export
plot_distribution_semaine <- function(trajet) {
  trajet_weekday <- trajet |>
    filtre_anomalie() |>
    calcul_distribution_semaine() |>
    dplyr::mutate(
      jour = forcats::fct_recode(
        factor(`Jour de la semaine`),
        "lundi" = "1",
        "mardi" = "2",
        "mercredi" = "3",
        "jeudi" = "4",
        "vendredi" = "5",
        "samedi" = "6",
        "dimanche" = "7"
      )
    )

  ggplot2::ggplot(trajet_weekday) +
    ggplot2::aes(x = jour, y = trajets) +
    ggplot2::geom_col()
}
