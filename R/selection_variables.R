#' Sélectionner un groupe de variables
#'
#' Sélectionne automatiquement des variables selon les canaux et les types
#' demandés.
#'
#' @param df Tableau de données.
#' @param canaux Canaux à sélectionner.
#' @param types Types de variables à sélectionner parmi `"stats"`,
#' `"haralick"`, `"percentiles"`, `"morpho"`.
#'
#' @return Un vecteur de noms de colonnes.
#' @export
selectionner_variables <- function(df,
                                   canaux = canaux_defaut(),
                                   types = c("stats", "haralick", "percentiles", "morpho")) {
  noms <- colnames(df)
  vars <- character(0)

  if ("morpho" %in% types) {
    vars <- c(vars, intersect(variables_morpho_defaut(), noms))
  }

  for (canal in canaux) {
    if ("stats" %in% types) {
      vars_stats <- paste(canal, mesures_stats_defaut(), sep = "_")
      vars <- c(vars, intersect(vars_stats, noms))
    }

    if ("haralick" %in% types) {
      vars_har <- noms[startsWith(noms, paste0(canal, "_har_"))]
      vars <- c(vars, vars_har)
    }

    if ("percentiles" %in% types) {
      vars_p <- noms[startsWith(noms, paste0(canal, "_p"))]
      vars <- c(vars, vars_p)
    }
  }

  unique(vars)
}

#' Voir les variables sélectionnées
#'
#' @param tableau Tableau de données.
#' @param canaux Canaux à sélectionner.
#' @param types Types à sélectionner.
#'
#' @return Invisiblement, le vecteur des variables trouvées.
#' @export
voir_variables_selectionnees <- function(tableau,
                                         canaux = canaux_defaut(),
                                         types = c("stats", "haralick", "percentiles", "morpho")) {
  vars <- selectionner_variables(
    df = tableau,
    canaux = canaux,
    types = types
  )

  cat("\nVariables trouvées :", length(vars), "\n")
  print(vars)

  invisible(vars)
}
