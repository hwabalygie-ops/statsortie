#' Creation automatique de 8 types de graphiques ggplot2
#'
#' Genere un graphique ggplot2 pret a publier parmi 8 types standards :
#' histogramme, densite, boxplot, violon, barres, dispersion, evolution, heatmap.
#' @param donnees Un data.frame.
#' @param type Type de graphique : "histogramme", "densite", "boxplot", "violon",
#'   "barres", "dispersion", "evolution" ou "heatmap".
#' @param x Nom de la variable en abscisse.
#' @param y Nom de la variable en ordonnee (optionnel selon le type).
#' @param groupe Nom de la variable de couleur/remplissage (optionnel).
#' @param titre Titre principal du graphique (optionnel).
#' @importFrom rlang .data
#' @return Un objet ggplot2.
#' @examples
#' d <- donnees_sortie_exemple()
#' creer_graphique(d, type = "boxplot", x = "groupe", y = "score", groupe = "groupe")
#' @export
creer_graphique <- function(donnees,
                            type = c("histogramme", "densite", "boxplot", "violon",
                                     "barres", "dispersion", "evolution", "heatmap"),
                            x, y = NULL, groupe = NULL, titre = NULL) {
  if (!is.data.frame(donnees)) stop("'donnees' doit etre un data.frame.")
  type <- match.arg(type)
  aes_base <- if (is.null(y)) {
    ggplot2::aes(x = .data[[x]])
  } else {
    ggplot2::aes(x = .data[[x]], y = .data[[y]])
  }
  p <- ggplot2::ggplot(donnees, aes_base)
  if (type == "histogramme") {
    p <- p + ggplot2::geom_histogram(bins = 15, fill = "#2B6CB0", color = "white", alpha = 0.85)
  } else if (type == "densite") {
    p <- if (is.null(groupe)) {
      p + ggplot2::geom_density(fill = "#3182CE", alpha = 0.4)
    } else {
      p + ggplot2::geom_density(ggplot2::aes(fill = .data[[groupe]]), alpha = 0.4)
    }
  } else if (type == "boxplot") {
    p <- if (is.null(groupe)) {
      p + ggplot2::geom_boxplot(fill = "#63B3ED", alpha = 0.8)
    } else {
      p + ggplot2::geom_boxplot(ggplot2::aes(fill = .data[[groupe]]), alpha = 0.8)
    }
  } else if (type == "violon") {
    p <- if (is.null(groupe)) {
      p + ggplot2::geom_violin(fill = "#90CDF4", trim = FALSE) + ggplot2::geom_boxplot(width = 0.15)
    } else {
      p + ggplot2::geom_violin(ggplot2::aes(fill = .data[[groupe]]), trim = FALSE)
    }
  } else if (type == "barres") {
    p <- if (is.null(groupe)) {
      p + ggplot2::geom_bar(fill = "#2C5282")
    } else {
      p + ggplot2::geom_bar(ggplot2::aes(fill = .data[[groupe]]), position = "dodge")
    }
  } else if (type == "dispersion") {
    p <- if (is.null(groupe)) {
      p + ggplot2::geom_point(color = "#2B6CB0", size = 2.5, alpha = 0.8) +
        ggplot2::geom_smooth(method = "lm", se = TRUE, color = "#E53E3E")
    } else {
      p + ggplot2::geom_point(ggplot2::aes(color = .data[[groupe]]), size = 2.5, alpha = 0.8)
    }
  } else if (type == "evolution") {
    p <- if (is.null(groupe)) {
      p + ggplot2::stat_summary(fun = mean, geom = "line", group = 1, linewidth = 1) +
        ggplot2::stat_summary(fun = mean, geom = "point", size = 3)
    } else {
      p + ggplot2::stat_summary(ggplot2::aes(color = .data[[groupe]], group = .data[[groupe]]),
                                fun = mean, geom = "line", linewidth = 1) +
        ggplot2::stat_summary(ggplot2::aes(color = .data[[groupe]]), fun = mean, geom = "point", size = 3)
    }
  } else {
    nums <- donnees[, vapply(donnees, is.numeric, logical(1)), drop = FALSE]
    mc <- stats::cor(nums, use = "pairwise.complete.obs")
    df_cor <- as.data.frame(as.table(mc))
    names(df_cor) <- c("Var1", "Var2", "Correlation")
    p <- ggplot2::ggplot(df_cor, ggplot2::aes(x = .data[["Var1"]], y = .data[["Var2"]], fill = .data[["Correlation"]])) +
      ggplot2::geom_tile(color = "white") +
      ggplot2::scale_fill_gradient2(low = "#E53E3E", mid = "white", high = "#2B6CB0", midpoint = 0, limits = c(-1, 1))
  }
  if (!is.null(titre)) p <- p + ggplot2::labs(title = titre)
  p + theme_personnalise()
}
