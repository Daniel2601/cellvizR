#' Voir les mots-clés disponibles
#'
#' Affiche les canaux, types et mesures usuels.
#'
#' @return Invisiblement, une liste.
#' @export
voir_mots_cles <- function() {
  cat("\n--- Canaux disponibles ---\n")
  print(canaux_defaut())

  cat("\n--- Types logiques disponibles ---\n")
  print(c("stats", "haralick", "percentiles", "morpho"))

  cat("\n--- Mesures simples disponibles ---\n")
  print(mesures_stats_defaut())

  cat("\n--- Percentiles disponibles ---\n")
  print(mesures_percentiles_defaut())

  cat("\n--- Variables morphologiques disponibles ---\n")
  print(variables_morpho_defaut())

  invisible(list(
    canaux = canaux_defaut(),
    types = c("stats", "haralick", "percentiles", "morpho"),
    stats = mesures_stats_defaut(),
    percentiles = mesures_percentiles_defaut(),
    morpho = variables_morpho_defaut()
  ))
}

#' Chercher un mot-clé dans les noms de variables
#'
#' @param tableau Tableau de données.
#' @param mot_cle Mot-clé à rechercher.
#'
#' @return Invisiblement, le vecteur des variables trouvées.
#' @export
chercher_mot_cle <- function(tableau, mot_cle) {
  vars <- colnames(tableau)
  res <- vars[grepl(mot_cle, vars, fixed = TRUE)]

  cat("\nVariables contenant :", mot_cle, "\n")
  print(res)

  invisible(res)
}
