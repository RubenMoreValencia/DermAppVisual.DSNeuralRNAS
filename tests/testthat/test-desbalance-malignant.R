testthat::test_that("control de desbalance mueve malignant debil a frontera", {
  decision <- data.frame(
    clase_real = c("benign", "malignant", "benign"),
    clase_predicha = c("malignant", "malignant", "benign"),
    prob_max = c(0.60, 0.70, 0.80),
    margen = c(0.20, 0.30, 0.40),
    zona_decision = c("decision_aceptada", "decision_aceptada", "decision_aceptada"),
    motivo_decision = c("ok", "ok", "ok"),
    clase_borde = c("malignant", "malignant", "benign"),
    clase_forma = c("benign", "malignant", "benign"),
    clase_textura = c("malignant", "malignant", "benign"),
    stringsAsFactors = FALSE
  )

  out <- aplicar_control_desbalance_malignant(
    decision,
    umbral_prob_malignant = 0.64,
    umbral_margen_malignant = 0.24,
    min_apoyo_fuerte_malignant = 2
  )

  testthat::expect_equal(out$zona_decision[1], "frontera_revision")
  testthat::expect_equal(out$zona_decision[2], "decision_aceptada")
  testthat::expect_equal(out$zona_decision[3], "decision_aceptada")
  testthat::expect_true("apoyo_fuerte_malignant" %in% names(out))
})

testthat::test_that("resumen de desbalance calcula falsos positivos malignant aceptados", {
  decision <- data.frame(
    clase_real = c("benign", "malignant", "benign", "malignant"),
    clase_predicha = c("malignant", "malignant", "benign", "benign"),
    zona_decision = c("decision_aceptada", "decision_aceptada", "decision_aceptada", "frontera_revision"),
    stringsAsFactors = FALSE
  )

  res <- resumir_politica_desbalance_malignant(decision, "x")
  testthat::expect_equal(res$n_fp_malignant_total, 1)
  testthat::expect_equal(res$n_fp_malignant_aceptados, 1)
  testthat::expect_equal(res$n_pred_malignant_aceptadas, 2)
})
