#' Colonnes problématiques par défaut
#'
#' Retourne la liste des colonnes connues comme problématiques dans certains
#' traitements multivariés.
#'
#' @return Un vecteur de caractères.
#' @export
colonnes_problematiques_defaut <- function() {
  c(
    "dic_har_corr_f2",
    "dic_har_imc1_f11"
  )
}

#' Variables morphologiques par défaut
#'
#' @return Un vecteur de caractères.
#' @export
variables_morpho_defaut <- function() {
  c(
    "area_um2",
    "length_um",
    "circularity",
    "solidity",
    "max_diam_um",
    "min_diam_um"
  )
}

#' Mesures statistiques simples par défaut
#'
#' @return Un vecteur de caractères.
#' @export
mesures_stats_defaut <- function() {
  c("mean", "sd", "min", "max", "median")
}

#' Percentiles par défaut
#'
#' @return Un vecteur de caractères.
#' @export
mesures_percentiles_defaut <- function() {
  c("p1", "p5", "p10", "p20", "p30", "p40", "p50", "p60", "p70", "p80", "p90", "p95", "p99")
}

#' Canaux par défaut
#'
#' @return Un vecteur de caractères.
#' @export
canaux_defaut <- function() {
  c("hoechst", "mito", "liso", "dic")
}
