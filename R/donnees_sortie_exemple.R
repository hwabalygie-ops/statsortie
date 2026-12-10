#' Jeu de donnees fictif pour tester statsortie
#'
#' Genere un tableau complet avec groupes, temps, variables continues et
#' categorielles pour tester les graphiques, tableaux et exports.
#' @param n Nombre d'observations (defaut : 90).
#' @param graine Graine aleatoire (defaut : 123).
#' @return Un data.frame pret pour la visualisation.
#' @examples
#' dim(donnees_sortie_exemple())
#' @export
donnees_sortie_exemple <- function(n = 90, graine = 123) {
  set.seed(graine)
  groupe <- rep(c("Controle", "Traitement_A", "Traitement_B"), length.out = n)
  temps <- rep(c("T0", "T1", "T2"), each = ceiling(n / 3))[seq_len(n)]
  categorie <- sample(c("Faible", "Moyen", "Eleve"), n, replace = TRUE)
  score <- round(stats::rnorm(n, mean = 50, sd = 10) + ifelse(groupe == "Traitement_B", 8, 0), 1)
  mesure_x <- round(stats::rnorm(n, mean = 20, sd = 5), 1)
  mesure_y <- round(mesure_x * 1.4 + stats::rnorm(n, mean = 3, sd = 4), 1)
  data.frame(
    groupe = groupe, temps = temps, categorie = categorie,
    score = score, mesure_x = mesure_x, mesure_y = mesure_y,
    stringsAsFactors = FALSE
  )
}
