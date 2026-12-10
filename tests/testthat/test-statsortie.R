test_that("Graphiques, tableaux et exports multi-formats fonctionnent", {
  d <- donnees_sortie_exemple(n = 60, graine = 42)
  expect_equal(nrow(d), 60)

  g1 <- creer_graphique(d, type = "boxplot", x = "groupe", y = "score", groupe = "groupe")
  expect_s3_class(g1, "ggplot")

  g2 <- creer_graphique(d, type = "heatmap", x = "score")
  expect_s3_class(g2, "ggplot")

  ft <- creer_tableau(d, type = "descriptif", titre = "Resume")
  expect_s3_class(ft, "flextable")

  f_csv <- tempfile(fileext = ".csv")
  exporter(head(d), f_csv)
  expect_true(file.exists(f_csv))

  f_xlsx <- tempfile(fileext = ".xlsx")
  exporter(head(d), f_xlsx)
  expect_true(file.exists(f_xlsx))

  f_docx <- tempfile(fileext = ".docx")
  exporter(ft, f_docx)
  expect_true(file.exists(f_docx))

  f_png <- tempfile(fileext = ".png")
  exporter(g1, f_png)
  expect_true(file.exists(f_png))
})
