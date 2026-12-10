#' Mise en forme et habillage d'un tableau flextable
#'
#' Applique une mise en page soignee (police, couleur d'en-tete, zebra, bordures
#' et ajustement automatique des largeurs) a un data.frame ou un objet flextable.
#' @param objet Un data.frame ou un objet flextable.
#' @param couleur_entete Couleur hexadecimale de l'en-tete (defaut : "#1B365D").
#' @param zebra Logique pour alterner la couleur des lignes (defaut : TRUE).
#' @param taille_police Taille de police du tableau (defaut : 10).
#' @return Un objet flextable mis en forme.
#' @examples
#' style_tableau(head(donnees_sortie_exemple()))
#' @export
style_tableau <- function(objet, couleur_entete = "#1B365D", zebra = TRUE, taille_police = 10) {
  ft <- if (inherits(objet, "flextable")) objet else flextable::flextable(as.data.frame(objet))
  ft <- flextable::fontsize(ft, size = taille_police, part = "all")
  ft <- flextable::bg(ft, bg = couleur_entete, part = "header")
  ft <- flextable::color(ft, color = "white", part = "header")
  ft <- flextable::bold(ft, part = "header")
  if (zebra && nrow(ft[["body"]][["dataset"]]) > 1) {
    lignes_paires <- seq(2, nrow(ft[["body"]][["dataset"]]), by = 2)
    ft <- flextable::bg(ft, i = lignes_paires, bg = "#F7FAFC", part = "body")
  }
  ft <- flextable::border_outer(ft, border = officer::fp_border(color = "#CBD5E0", width = 1))
  ft <- flextable::border_inner_h(ft, border = officer::fp_border(color = "#E2E8F0", width = 0.5))
  flextable::autofit(ft)
}
