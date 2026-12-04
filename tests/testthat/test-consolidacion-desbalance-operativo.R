test_that("score operativo se calcula", {
  comp <- data.frame(
    politica = c("p1", "p2"),
    n_total = c(100, 100),
    accuracy_aceptadas = c(0.85, 0.92),
    cobertura_aceptadas = c(0.70, 0.60),
    precision_malignant_aceptadas = c(0.35, 0.45),
    recall_malignant_aceptadas = c(0.80, 0.70),
    n_fp_malignant_aceptados = c(20, 10),
    perfil_desbalance = c("sensible", "balanceado")
  )
  out <- agregar_score_operativo_desbalance(comp)
  expect_true("score_operativo_ds" %in% names(out))
  expect_true(all(!is.na(out$score_operativo_ds)))
})

test_that("seleccion operativo respeta restricciones", {
  comp <- data.frame(
    politica = c("base", "bal", "estr"),
    n_total = c(100, 100, 100),
    accuracy_aceptadas = c(0.82, 0.91, 0.98),
    cobertura_aceptadas = c(0.75, 0.63, 0.40),
    precision_malignant_aceptadas = c(0.30, 0.36, 1.00),
    recall_malignant_aceptadas = c(0.85, 0.72, 0.04),
    n_fp_malignant_aceptados = c(30, 12, 0),
    perfil_desbalance = c(NA, "balanceado", "estricto")
  )
  sel <- seleccionar_perfil_operativo_desbalance(comp)
  expect_equal(sel$perfil_desbalance, "balanceado")
})
