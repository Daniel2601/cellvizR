#' Faire un boxplot simple
#'
#' Affiche et enregistre un boxplot avec points individuels en beeswarm
#' pour une variable numérique.
#'
#' @param tableau Tableau de données.
#' @param variable Variable à représenter.
#' @param groupe_col Nom de la colonne des groupes.
#' @param groupes_a_garder Groupes à conserver.
#' @param titre Titre du graphique.
#' @param ylab Label personnalisé pour l'axe y.
#' @param dossier_sortie Dossier de sauvegarde.
#' @param nom_fichier Nom du fichier de sortie.
#'
#' @return Une liste contenant le graphique et les données utilisées.
#' @export
faire_boxplot_simple <- function(tableau,
                                 variable,
                                 groupe_col = "Groupe",
                                 groupes_a_garder = NULL,
                                 titre = NULL,
                                 ylab = NULL,
                                 dossier_sortie = "figures",
                                 nom_fichier = NULL) {
  var <- construire_nom_variable(variable)

  if (!(var %in% colnames(tableau))) {
    stop(paste("La variable", var, "est absente du tableau."))
  }

  if (!(groupe_col %in% colnames(tableau))) {
    stop(paste("La colonne", groupe_col, "est absente du tableau."))
  }

  if (!is.numeric(tableau[[var]])) {
    stop("La variable choisie doit être numérique.")
  }

  df <- tableau[, c(groupe_col, var), drop = FALSE]
  colnames(df) <- c("Groupe", "Mesure")

  df$Mesure[is.nan(df$Mesure)] <- NA

  if (!is.null(groupes_a_garder)) {
    groupes_a_garder <- intersect(groupes_a_garder, unique(as.character(df$Groupe)))
    df <- df[as.character(df$Groupe) %in% groupes_a_garder, , drop = FALSE]
  }

  df <- df[stats::complete.cases(df), , drop = FALSE]

  if (!is.null(groupes_a_garder)) {
    df$Groupe <- factor(df$Groupe, levels = groupes_a_garder)
  } else {
    df$Groupe <- factor(df$Groupe)
  }

  if (is.null(titre)) {
    titre <- paste("Distribution de :", var)
  }

  p <- ggplot2::ggplot(df, ggplot2::aes(x = Groupe, y = Mesure, fill = Groupe)) +
    ggplot2::geom_boxplot(
      width = 0.6,
      outlier.shape = NA,
      alpha = 0.7,
      color = "black",
      linewidth = 0.3
    ) +
    ggbeeswarm::geom_beeswarm(
      color = "black",
      alpha = 0.5,
      size = 0.5,
      cex = 0.75,
      priority = "random"
    ) +
    ggprism::scale_fill_prism() +
    ggprism::theme_prism() +
    ggplot2::labs(
      x = "Groupe",
      y = if (is.null(ylab)) var else ylab,
      title = titre
    ) +
    ggplot2::theme(legend.position = "none")

  dir.create(dossier_sortie, showWarnings = FALSE)

  if (is.null(nom_fichier)) {
    if (is.null(groupes_a_garder)) {
      nom_fichier <- paste0("boxplot_", var, "_tous_groupes.png")
    } else {
      nom_fichier <- paste0("boxplot_", var, "_", paste(groupes_a_garder, collapse = "_"), ".png")
    }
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
    variable = var,
    nom_fichier = nom_fichier
  ))
}
