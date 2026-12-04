test_that("calibracion de coherencia critica genera grilla y seleccion", {
  pred <- data.frame(
    id_imagen = paste0("img", 1:8),
    clase_real = c("benign", "benign", "malignant", "malignant", "benign", "malignant", "benign", "malignant"),
    clase_predicha = c("benign", "malignant", "malignant", "benign", "benign", "malignant", "benign", "malignant"),
    prob_max = c(0.70, 0.58, 0.66, 0.57, 0.63, 0.69, 0.61, 0.64),
    margen = c(0.30, 0.14, 0.25, 0.13, 0.23, 0.31, 0.19, 0.24),
    acuerdo_representaciones = c(1, 1, 1, 1, .8, 1, .8, 1),
    balance_votos_visuales = c(5, 5, 5, 5, 3, 5, 3, 5),
    familia_dominante = c("benign", "malignant", "malignant", "benign", "benign", "malignant", "benign", "malignant"),
    tipo_conflicto_visual = c("coherencia_alta", "coherencia_alta", "coherencia_alta", "coherencia_alta", "coherencia_alta", "coherencia_alta", "coherencia_alta", "coherencia_alta"),
    stringsAsFactors = FALSE
  )

  cal <- calibrar_umbral_coherencia_visual_critica(
    pred,
    grilla_prob_estable = c(0.60, 0.64),
    grilla_margen_estable = c(0.20, 0.24)
  )
  expect_s3_class(cal, "data.frame")
  expect_equal(nrow(cal), 4)
  expect_true(all(c("accuracy_aceptadas", "cobertura_aceptadas", "score_prudente") %in% names(cal)))

  sel <- seleccionar_politica_coherencia_critica(cal, accuracy_min_aceptadas = 0.50, cobertura_min_aceptadas = 0.10)
  expect_equal(nrow(sel), 1)

  dec <- aplicar_politica_coherencia_visual_calibrada(pred, sel)
  expect_equal(nrow(dec), nrow(pred))
  expect_true("subtipo_coherencia_visual" %in% names(dec))
})
