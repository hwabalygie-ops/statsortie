#' Construction et formatage de tableaux statistiques publies
#'
#' Genere un tableau formate flextable parmi 5 types standards :
#' descriptif, contingence, test, regression ou synthese.
#' @param donnees Un data.frame (ou liste de resultats pour "test"/"regression").
#' @param type Type de tableau : "descriptif", "contingence", "test", "regression", "synthese".
#' @param var1 Nom de la premiere variable (pour descriptif ou contingence).
#' @param var2 Nom de la seconde variable (pour contingence ou descriptif par groupe).
#' @param titre Titre (caption) du tableau (optionnel).
#' @return Un objet flextable mis en forme.
#' @examples
#' d <- donnees_sortie_exemple()
#' creer_tableau(d, type = "contingence", var1 = "groupe", var2 = "categorie")
#' @export
creer_tableau <- function(donnees,
                          type = c("descriptif", "contingence", "test", "regression", "synthese"),
                          var1 = NULL, var2 = NULL, titre = NULL) {
  type <- match.arg(type)
  if (type == "contingence") {
    tab <- as.data.frame.matrix(table(donnees[[var1]], donnees[[var2]]))
    df_out <- cbind(Modalite = rownames(tab), tab)
    rownames(df_out) <- NULL
  } else if (type == "descriptif") {
    nums <- if (!is.null(var1)) var1 else names(donnees)[vapply(donnees, is.numeric, logical(1))]
    df_out <- do.call(rbind, lapply(nums, function(v) {
      x <- donnees[[v]]
      data.frame(
        Variable = v,
        N = sum(!is.na(x)),
        Moyenne = round(mean(x, na.rm = TRUE), 2),
        Ecart_Type = round(stats::sd(x, na.rm = TRUE), 2),
        Mediane = round(stats::median(x, na.rm = TRUE), 2),
        IQR = round(stats::IQR(x, na.rm = TRUE), 2),
        stringsAsFactors = FALSE
      )
    }))
  } else {
    df_out <- as.data.frame(donnees)
  }
  ft <- style_tableau(df_out)
  if (!is.null(titre)) ft <- flextable::set_caption(ft, caption = titre)
  ft
}
