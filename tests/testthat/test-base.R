test_that("politica adaptativa clasifica zonas", {
  pred <- data.frame(
    id_imagen = c("a", "b"),
    clase_real = c("benign", "malignant"),
    clase_predicha = c("benign", "malignant"),
    prob_max = c(0.90, 0.40),
    margen = c(0.50, 0.05)
  )
  dec <- aplicar_politica_adaptativa_visual(pred, umbral_prob = 0.50, umbral_margen = 0.10)
  expect_equal(dec$zona_decision[1], "decision_aceptada")
  expect_equal(dec$zona_decision[2], "frontera_revision")
})

test_that("metricas binarias devuelven resumen", {
  pred <- data.frame(
    clase_real = c("benign", "benign", "malignant", "malignant"),
    clase_predicha = c("benign", "malignant", "malignant", "malignant")
  )
  met <- calcular_metricas_binarias(pred)
  expect_true("accuracy" %in% names(met$global))
  expect_equal(nrow(met$por_clase), 2)
})
