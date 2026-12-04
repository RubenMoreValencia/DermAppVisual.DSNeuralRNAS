test_that("predecir_centroides_visual soporta una sola imagen", {
  set.seed(10)
  datos <- data.frame(
    id_imagen = paste0("img", 1:6),
    clase_binaria = rep(c("benign", "malignant"), each = 3),
    rasgo_1 = c(0.1, 0.2, 0.15, 0.8, 0.9, 0.85),
    rasgo_2 = c(0.2, 0.3, 0.25, 0.7, 0.8, 0.75),
    stringsAsFactors = FALSE
  )

  modelo <- entrenar_centroides_visual(
    datos,
    clase_col = "clase_binaria",
    rasgos = c("rasgo_1", "rasgo_2")
  )

  nuevo <- datos[1, c("id_imagen", "rasgo_1", "rasgo_2"), drop = FALSE]
  pred <- predecir_centroides_visual(modelo, nuevo)

  expect_equal(nrow(pred), 1)
  expect_true(all(c("clase_predicha", "prob_benign", "prob_malignant", "margen") %in% names(pred)))
  expect_true(pred$clase_predicha %in% c("benign", "malignant"))
})
