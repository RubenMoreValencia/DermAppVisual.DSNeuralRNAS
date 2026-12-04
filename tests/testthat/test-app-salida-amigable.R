test_that("tabla vertical de decision evita salida horizontal extensa", {
  decision <- data.frame(
    clase_predicha = "malignant",
    zona_decision = "frontera_revision",
    motivo_decision = "caso enviado a frontera por evidencia malignant insuficiente y margen sensible",
    coherencia_benign = 0.41,
    coherencia_malignant = 0.59,
    prob_max = 0.59,
    margen = 0.18,
    acuerdo_representaciones = 0.80,
    familia_dominante = "malignant",
    control_desbalance_malignant = "malignant_a_frontera_por_evidencia_insuficiente",
    perfil_desbalance_app = "balanceado",
    stringsAsFactors = FALSE
  )

  tabla <- tabla_decision_vertical_app(decision)
  expect_true(all(c("campo", "valor") %in% names(tabla)))
  expect_gt(nrow(tabla), 5)
  expect_true("Clase predicha" %in% tabla$campo)
})

test_that("resumen de tarjetas contiene campos principales", {
  decision <- data.frame(
    clase_predicha = "benign",
    zona_decision = "decision_aceptada",
    motivo_decision = "coherencia alta estable",
    coherencia_benign = 0.68,
    coherencia_malignant = 0.32,
    prob_max = 0.68,
    margen = 0.36,
    acuerdo_representaciones = 1,
    familia_dominante = "benign",
    stringsAsFactors = FALSE
  )

  r <- resumen_decision_tarjetas_app(decision)
  expect_equal(r$clase_predicha, "benign")
  expect_equal(r$zona_decision, "decision_aceptada")
  expect_equal(r$prob_max, 0.68)
})
