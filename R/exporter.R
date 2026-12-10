#' Exportation multi-formats (Word, Excel, PowerPoint, CSV, PNG)
#'
#' Exporte un tableau, une liste de tableaux ou un graphique ggplot2 vers
#' le format souhaite (.docx, .xlsx, .pptx, .csv ou .png).
#' @param objet Un data.frame, un objet flextable, un ggplot2 ou une liste nommee de data.frames.
#' @param fichier Chemin complet du fichier de sortie avec son extension.
#' @param titre Titre insere dans les documents Word ou PowerPoint (optionnel).
#' @param largeur Largeur en pouces pour l'export PNG (defaut : 7).
#' @param hauteur Hauteur en pouces pour l'export PNG (defaut : 5).
#' @param dpi Resolution en points par pouce pour l'export PNG (defaut : 300).
#' @return Le chemin du fichier cree (invisible).
#' @examples
#' tmp <- tempfile(fileext = ".csv")
#' exporter(head(donnees_sortie_exemple()), tmp)
#' @export
exporter <- function(objet, fichier, titre = "Resultats d'analyse",
                     largeur = 7, hauteur = 5, dpi = 300) {
  ext <- tolower(tools::file_ext(fichier))
  if (ext == "csv") {
    utils::write.csv(as.data.frame(objet), file = fichier, row.names = FALSE)
  } else if (ext == "xlsx") {
    if (is.list(objet) && !is.data.frame(objet) && !inherits(objet, "flextable")) {
      writexl::write_xlsx(objet, path = fichier)
    } else {
      df_x <- if (inherits(objet, "flextable")) objet[["body"]][["dataset"]] else as.data.frame(objet)
      openxlsx::write.xlsx(df_x, file = fichier)
    }
  } else if (ext == "png") {
    if (!inherits(objet, "ggplot")) stop("L'export PNG attend un objet ggplot2.")
    ggplot2::ggsave(filename = fichier, plot = objet, width = largeur, height = hauteur, dpi = dpi)
  } else if (ext == "docx") {
    doc <- officer::read_docx()
    doc <- officer::body_add_par(doc, titre, style = "heading 1")
    if (inherits(objet, "ggplot")) {
      tmp_png <- tempfile(fileext = ".png")
      ggplot2::ggsave(tmp_png, plot = objet, width = largeur, height = hauteur, dpi = dpi)
      doc <- officer::body_add_img(doc, src = tmp_png, width = 6, height = 4)
    } else {
      ft <- if (inherits(objet, "flextable")) objet else style_tableau(objet)
      doc <- flextable::body_add_flextable(doc, value = ft)
    }
    print(doc, target = fichier)
  } else if (ext == "pptx") {
    ppt <- officer::read_pptx()
    ppt <- officer::add_slide(ppt, layout = "Title and Content", master = "Office Theme")
    ppt <- officer::ph_with(ppt, value = titre, location = officer::ph_location_type(type = "title"))
    if (inherits(objet, "ggplot")) {
      ppt <- officer::ph_with(ppt, value = objet, location = officer::ph_location_type(type = "body"))
    } else {
      ft <- if (inherits(objet, "flextable")) objet else style_tableau(objet)
      ppt <- officer::ph_with(ppt, value = ft, location = officer::ph_location_type(type = "body"))
    }
    print(ppt, target = fichier)
  } else {
    stop("Extension non prise en charge : ", ext)
  }
  invisible(fichier)
}
