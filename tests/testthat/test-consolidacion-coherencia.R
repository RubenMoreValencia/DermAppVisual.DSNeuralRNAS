test_that("resumen de politica de coherencia calcula zonas", {
  decisiones <- data.frame(
    clase_real = c("benign", "benign", "malignant", "malignant"),
    clase_predicha = c("benign", "malignant", "malignant", "benign"),
    zona_decision = c("decision_aceptada", "decision_aceptada", "frontera_revision", "frontera_revision"),
    stringsAsFactors = FALSE
  )
  r <- resumir_politica_coherencia_visual(decisiones, "demo")
  expect_equal(r$n_total, 4)
  expect_equal(r$n_aceptadas, 2)
  expect_equal(r$n_frontera, 2)
  expect_equal(r$n_errores_aceptados, 1)
})

test_that("comparativo de politicas devuelve dos filas", {
  d1 <- data.frame(
    clase_real = c("benign", "malignant"),
    clase_predicha = c("benign", "benign"),
    zona_decision = c("decision_aceptada", "frontera_revision"),
    stringsAsFactors = FALSE
  )
  d2 <- data.frame(
    clase_real = c("benign", "malignant"),
    clase_predicha = c("benign", "benign"),
    zona_decision = c("decision_aceptada", "frontera_revision"),
    stringsAsFactors = FALSE
  )
  c <- comparar_politicas_coherencia_visual(d1, d2)
  expect_equal(nrow(c), 2)
  expect_true(all(c("controlada", "critica_calibrada") %in% c$politica))
})
