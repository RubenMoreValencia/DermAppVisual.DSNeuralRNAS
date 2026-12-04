test_that("calibracion gradual selecciona politica con columnas esperadas", {
  decision <- data.frame(
    clase_real = c("benign", "benign", "malignant", "malignant", "benign", "malignant"),
    clase_predicha = c("malignant", "benign", "malignant", "benign", "malignant", "malignant"),
    prob_max = c(0.58, 0.80, 0.67, 0.56, 0.72, 0.74),
    margen = c(0.17, 0.40, 0.25, 0.12, 0.30, 0.34),
    zona_decision = rep("decision_aceptada", 6),
    clase_borde = c("malignant", "benign", "malignant", "benign", "malignant", "malignant"),
    clase_forma = c("benign", "benign", "malignant", "benign", "malignant", "malignant"),
    clase_textura = c("malignant", "benign", "malignant", "malignant", "malignant", "malignant"),
    stringsAsFactors = FALSE
  )

  cal <- calibrar_control_desbalance_malignant_gradual(
    decision,
    perfil = "balanceado",
    grilla_prob_malignant = c(0.56, 0.70),
    grilla_margen_malignant = c(0.16, 0.28),
    grilla_apoyo_fuerte = c(1, 2),
    cobertura_min_aceptadas = 0.1,
    precision_min_malignant = 0.1,
    recall_min_malignant = 0.1,
    accuracy_min_aceptadas = 0.1
  )

  expect_true(is.data.frame(cal$calibracion))
  expect_true(is.data.frame(cal$politica))
  expect_true("score_gradual" %in% names(cal$calibracion))
  expect_true("perfil_desbalance" %in% names(cal$politica))
})


test_that("union interna de resumenes admite columnas no identicas", {
  a <- data.frame(politica = "base", n_total = 2, accuracy_aceptadas = 0.8)
  b <- data.frame(politica = "perfil", n_total = 2, accuracy_aceptadas = 0.9,
                  perfil_desbalance = "sensible")
  out <- DermAppVisual.DSNeuralRNAS:::.rbind_relleno_ds(list(a, b))
  expect_equal(nrow(out), 2)
  expect_true("perfil_desbalance" %in% names(out))
  expect_true(is.na(out$perfil_desbalance[1]))
})
