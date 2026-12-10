# statsortie

Production de graphiques ggplot2, tableaux formates flextable et exportation multi-formats (Word, Excel, PowerPoint, CSV, PNG).

## Installation

```r
# install.packages("remotes")
remotes::install_github("hwabalygie-ops/statsortie")
```

## Exemple rapide

```r
library(statsortie)

d <- donnees_sortie_exemple(n = 90, graine = 123)
g <- creer_graphique(d, type = "boxplot", x = "groupe", y = "score", groupe = "groupe")
ft <- creer_tableau(d, type = "descriptif", titre = "Statistiques descriptives")
exporter(ft, tempfile(fileext = ".docx"))
```

## Updating / Mise a jour

```r
remotes::install_github("hwabalygie-ops/statsortie", upgrade = "never")
packageVersion("statsortie")
verifier_mise_a_jour()
```
