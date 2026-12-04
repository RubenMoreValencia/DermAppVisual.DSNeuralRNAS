test_that("resumen test operativo app calcula tablas", {
  decision <- data.frame(
    clase_real = c("benign", "benign", "malignant", "malignant"),
    clase_predicha = c("benign", "malignant", "malignant", "benign"),
    zona_decision = c("decision_aceptada", "frontera_revision", "decision_aceptada", "frontera_revision"),
    stringsAsFactors = FALSE
  )
  res <- resumir_test_operativo_app(decision)
  expect_true(is.list(res))
  expect_true("resumen" %in% names(res))
  expect_equal(res$resumen$valor[res$resumen$indicador == "n_total"], 4)
})

test_that("tabla decision app es compacta", {
  decision <- data.frame(
    clase_predicha = "benign",
    zona_decision = "decision_aceptada",
    motivo_decision = "prueba",
    coherencia_benign = 0.7,
    coherencia_malignant = 0.3,
    prob_max = 0.7,
    margen = 0.4,
    acuerdo_representaciones = 1,
    stringsAsFactors = FALSE
  )
  tb <- tabla_decision_app(decision)
  expect_equal(nrow(tb), 1)
  expect_true("zona_decision" %in% names(tb))
})

test_that("resolver_ruta_modelo_app resuelve archivo existente", {
  tmp <- tempfile(fileext = ".rds")
  saveRDS(list(a = 1), tmp)
  expect_true(file.exists(resolver_ruta_modelo_app(tmp, "tmp")))
})

test_that("extraer_decision_operativa_app lee objeto directo y envuelto", {
  d <- data.frame(clase_real = "benign", clase_predicha = "benign", zona_decision = "decision_aceptada")
  obj <- list(decision_test_operativa = d)
  expect_equal(nrow(extraer_decision_operativa_app(obj)), 1)
  expect_equal(nrow(extraer_decision_operativa_app(list(objeto_operativo = obj))), 1)
})
