test_that("politica critica envia coherencia alta sensible a frontera", {
  pred <- data.frame(
    id_imagen = c("a", "b", "c"),
    clase_real = c("benign", "malignant", "benign"),
    clase_predicha = c("benign", "malignant", "malignant"),
    prob_max = c(0.61, 0.70, 0.58),
    margen = c(0.25, 0.30, 0.18),
    acuerdo_representaciones = c(1, 1, 1),
    balance_votos_visuales = c(5, 5, 5),
    tipo_conflicto_visual = c("coherencia_alta", "coherencia_alta", "coherencia_alta"),
    familia_dominante = c("benign", "malignant", "malignant"),
    stringsAsFactors = FALSE
  )

  out <- aplicar_politica_coherencia_visual_critica(
    pred,
    umbral_prob_estable = 0.62,
    umbral_margen_estable = 0.22
  )

  expect_equal(out$zona_decision[1], "frontera_revision")
  expect_equal(out$zona_decision[2], "decision_aceptada")
  expect_equal(out$zona_decision[3], "frontera_revision")
  expect_true("subtipo_coherencia_visual" %in% names(out))
})

test_that("resumen de errores por coherencia devuelve indicadores", {
  decisiones <- data.frame(
    clase_real = c("benign", "benign", "malignant", "malignant"),
    clase_predicha = c("benign", "malignant", "malignant", "benign"),
    zona_decision = c("decision_aceptada", "decision_aceptada", "frontera_revision", "frontera_revision"),
    tipo_conflicto_visual = c("coherencia_alta", "coherencia_alta", "coherencia_media", "conflicto_visual_alto"),
    subtipo_coherencia_visual = c("coherencia_alta_estable", "coherencia_alta_sensible", "coherencia_media", "conflicto_visual_alto"),
    stringsAsFactors = FALSE
  )
  res <- resumir_control_errores_coherencia(decisiones)
  expect_equal(res$n_errores_aceptados, 1)
  expect_equal(res$n_errores_frontera, 1)
  expect_equal(res$accuracy_aceptadas, 0.5)
  expect_equal(res$accuracy_frontera, 0.5)
})
