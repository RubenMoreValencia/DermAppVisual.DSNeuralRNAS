test_that("reporte de base completa se genera con objeto minimo", {
  objeto <- list(
    resumen_ejecucion = data.frame(n_metadata = 10, n_train = 6, n_test = 4),
    metricas_globales_test = data.frame(n = 4, accuracy = 0.75),
    metricas_por_clase_test = data.frame(clase = c("benign", "malignant"), f1 = c(0.7, 0.8)),
    pesos_familias = data.frame(familia_visual = c("color", "borde"), peso = c(0.4, 0.6)),
    comparativo_politicas_test = data.frame(politica = c("controlada", "prudente"), accuracy_aceptadas = c(0.8, 0.9)),
    politica_prudente = data.frame(umbral_prob_estable = 0.62, umbral_margen_estable = 0.16),
    politica_balanceada = data.frame(umbral_prob_estable = 0.56, umbral_margen_estable = 0.16)
  )
  archivo <- tempfile(fileext = ".md")
  ruta <- generar_reporte_base_completa_png128(objeto, archivo = archivo)
  expect_true(file.exists(ruta))
})

test_that("guardar consolidacion de base completa exporta rutas", {
  objeto <- list(
    resumen_ejecucion = data.frame(n_metadata = 10, n_train = 6, n_test = 4),
    metricas_globales_test = data.frame(n = 4, accuracy = 0.75),
    metricas_por_clase_test = data.frame(clase = c("benign", "malignant"), f1 = c(0.7, 0.8)),
    pesos_familias = data.frame(familia_visual = c("color", "borde"), peso = c(0.4, 0.6)),
    calibracion_train = data.frame(umbral_prob_estable = 0.62, umbral_margen_estable = 0.16),
    politica_prudente = data.frame(umbral_prob_estable = 0.62, umbral_margen_estable = 0.16),
    politica_balanceada = data.frame(umbral_prob_estable = 0.56, umbral_margen_estable = 0.16),
    comparativo_politicas_test = data.frame(politica = c("controlada", "prudente"), accuracy_aceptadas = c(0.8, 0.9)),
    decision_test_prudente = data.frame(clase_real = "benign", clase_predicha = "benign", zona_decision = "decision_aceptada"),
    decision_test_balanceada = data.frame(clase_real = "benign", clase_predicha = "benign", zona_decision = "decision_aceptada")
  )
  salida <- tempfile("base_completa_")
  rutas <- guardar_consolidacion_base_completa_png128(objeto, salida_dir = salida)
  expect_true(file.exists(rutas$modelo))
  expect_true(file.exists(rutas$comparativo))
  expect_true(file.exists(rutas$reporte))
})
