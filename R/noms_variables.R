#' Construire un nom de variable
#'
#' Permet de construire un nom de variable à partir :
#' - d'une chaîne de caractères, par ex. `"mito_mean"`
#' - d'une liste de type `list(variable = "area_um2")`
#' - d'une liste de type `list(canal = "mito", mesure = "mean")`
#'
#' @param spec Spécification de variable.
#'
#' @return Une chaîne de caractères.
#' @export
construire_nom_variable <- function(spec) {
  if (is.character(spec) && length(spec) == 1) {
    return(spec)
  }

  if (!is.list(spec)) {
    stop("La spécification doit être soit une chaîne, soit une liste.")
  }

  if (!is.null(spec$variable)) {
    return(spec$variable)
  }

  if (!is.null(spec$canal) && !is.null(spec$mesure)) {
    return(paste(spec$canal, spec$mesure, sep = "_"))
  }

  stop("Utiliser soit 'mito_mean', soit list(variable='area_um2'), soit list(canal='mito', mesure='mean').")
}

#' Fabriquer un nom automatique pour deux variables
#'
#' @param xvar Nom de la variable x.
#' @param yvar Nom de la variable y.
#'
#' @return Une chaîne de caractères.
#' @export
fabriquer_nom_subset_2vars <- function(xvar, yvar) {
  paste0(xvar, "_vs_", yvar)
}
