#' Faire un scatter plot simple
#'
#' Affiche et enregistre un scatter plot pour deux variables numériques.
#'
#' @param tableau Tableau de données.
#' @param x Spécification de la variable x.
#' @param y Spécification de la variable y.
#' @param groupe_col Nom de la colonne des groupes.
#' @param titre Titre du graphique.
#' @param dossier_sortie Dossier de sauvegarde.
#' @param nom_fichier Nom du fichier de sortie.
#' @param ellipse Ajouter des ellipses par groupe.
#' @param centroides Ajouter les centroïdes des groupes.
#' @param regression Ajouter une droite de régression par groupe.
#' @param taille_points Taille des points.
#' @param alpha_points Transparence des points.
#' @param xlab Label personnalisé pour l'axe x.
#' @param ylab Label personnalisé pour l'axe y.
#'
#' @return Une liste contenant le graphique et les données utilisées.
#' @export
faire_scatter_simple <- function(tableau,
                                 x,
                                 y,
                                 groupe_col = "Groupe",
                                 titre = NULL,
                                 dossier_sortie = "figures",
                                 nom_fichier = NULL,
                                 ellipse = FALSE,
                                 centroides = FALSE,
                                 regression = FALSE,
                                 taille_points = 1.8,
                                 alpha_points = 0.7,
                                 xlab = NULL,
                                 ylab = NULL) {
  xvar <- construire_nom_variable(x)
  yvar <- construire_nom_variable(y)

  variables <- c(xvar, yvar)

  if (!all(variables %in% colnames(tableau))) {
    stop("Une ou deux variables sont absentes du tableau.")
  }

  if (!(groupe_col %in% colnames(tableau))) {
    stop(paste("La colonne", groupe_col, "est absente du tableau."))
  }

  if (!is.numeric(tableau[[xvar]]) || !is.numeric(tableau[[yvar]])) {
    stop("Les deux variables doivent être numériques.")
  }

  nom_subset <- fabriquer_nom_subset_2vars(xvar, yvar)

  df <- tableau[, c(xvar, yvar, groupe_col), drop = FALSE]
  colnames(df) <- c("xvar", "yvar", "Groupe")

  df$xvar[is.nan(df$xvar)] <- NA
  df$yvar[is.nan(df$yvar)] <- NA

  df <- df[stats::complete.cases(df), , drop = FALSE]
  df$Groupe <- droplevels(factor(df$Groupe))

  if (is.null(titre)) {
    titre <- paste("Scatter -", nom_subset)
  }

  p <- ggplot2::ggplot(df, ggplot2::aes(x = xvar, y = yvar, color = Groupe))

  if (ellipse) {
    p <- p +
      ggplot2::stat_ellipse(
        ggplot2::aes(fill = Groupe),
        geom = "polygon",
        alpha = 0.12,
        color = NA,
        show.legend = FALSE
      )
  }

  p <- p +
    ggplot2::geom_point(alpha = alpha_points, size = taille_points)

  if (regression) {
    p <- p + ggplot2::geom_smooth(method = "lm", se = FALSE, linewidth = 0.8)
  }

  p <- p +
    ggprism::scale_color_prism() +
    ggprism::scale_fill_prism() +
    ggprism::theme_prism() +
    ggplot2::labs(
      title = titre,
      x = if (is.null(xlab)) xvar else xlab,
      y = if (is.null(ylab)) yvar else ylab
    )

  if (centroides) {
    centres <- stats::aggregate(df[, c("xvar", "yvar")], by = list(df$Groupe), FUN = mean)
    colnames(centres)[1] <- "Groupe"

    p <- p +
      ggplot2::geom_point(
        data = centres,
        ggplot2::aes(x = xvar, y = yvar, color = Groupe),
        size = 4,
        shape = 4,
        stroke = 1.4,
        inherit.aes = FALSE
      )
  }

  dir.create(dossier_sortie, showWarnings = FALSE)

  if (is.null(nom_fichier)) {
    nom_fichier <- paste0("scatter_", nom_subset, ".png")
  }

  ggplot2::ggsave(
    filename = file.path(dossier_sortie, nom_fichier),
    plot = p,
    width = 7,
    height = 6,
    dpi = 300
  )

  print(p)

  invisible(list(
    plot = p,
    data = df,
    variables = c(xvar, yvar),
    nom_fichier = nom_fichier
  ))
}
