#' Theme graphique ggplot2 personnalise et reproductible
#'
#' Applique une charte graphique epuree (police, taille, legende, grille)
#' adaptee aux rapports scientifiques et presentations.
#' @param taille_base Taille de police de base (defaut : 11).
#' @param position_legende Position de la legende : "bottom", "top", "right", "none".
#' @param grille Logique indiquant si la grille majeure doit etre affichee (defaut : TRUE).
#' @return Un objet theme ggplot2.
#' @examples
#' library(ggplot2)
#' ggplot(donnees_sortie_exemple(), aes(x = score)) + geom_histogram(bins = 15) + theme_personnalise()
#' @export
theme_personnalise <- function(taille_base = 11,
                               position_legende = c("bottom", "top", "right", "none"),
                               grille = TRUE) {
  position_legende <- match.arg(position_legende)
  th <- ggplot2::theme_minimal(base_size = taille_base) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = taille_base + 2, hjust = 0),
      plot.subtitle = ggplot2::element_text(color = "#4A5568", size = taille_base),
      axis.title = ggplot2::element_text(face = "bold"),
      legend.position = position_legende,
      panel.grid.minor = ggplot2::element_blank()
    )
  if (!grille) {
    th <- th + ggplot2::theme(panel.grid.major = ggplot2::element_blank())
  }
  th
}
