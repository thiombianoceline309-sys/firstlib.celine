#' Filtrer les trajets selon les numéros de boucle
#'
#' @description
#' Cette fonction filtre un data.frame en ne conservant que les lignes
#' correspondant aux numéros de boucle spécifiés.
#'
#' @param data Un data.frame contenant au moins une colonne `boucle`.
#' @param boucles Un vecteur de numéros de boucle à sélectionner.
#'
#' @return Un data.frame filtré contenant uniquement les boucles sélectionnées.
#' @export
#'
#' @examples
#' df <- data.frame(boucle = c(1,2,3,2), valeur = c(10,20,30,40))
#' filtrer_trajet(df, c(2,3))
filtrer_trajet <- function(data, boucles) {
  if (!"Numéro de boucle" %in% names(data)) {
    stop("Le data.frame doit contenir une colonne 'Numéro de boucle'.")
  }
  data[data$`Numéro de boucle` %in% boucles, , drop = FALSE]
}



