test_that("pesos controlados DSNeuralRNAS normalizan y respetan familias", {
  metricas <- data.frame(
    familia_visual = c("color", "forma", "borde", "textura", "contraste"),
    macro_f1 = c(0.72, 0.75, 0.76, 0.75, 0.64),
    stringsAsFactors = FALSE
  )
  pesos <- calcular_pesos_familias_visual_ds_controlado(metricas)
  expect_equal(sum(pesos), 1, tolerance = 1e-8)
  expect_true(all(names(pesos) %in% metricas$familia_visual))
  expect_gt(pesos[["borde"]], pesos[["contraste"]])
})

test_that("politica controlada envia empates visuales a frontera", {
  pred <- data.frame(
    id_imagen = "x1",
    clase_real = "benign",
    coherencia_benign = 0.52,
    coherencia_malignant = 0.48,
    clase_predicha = "benign",
    prob_max = 0.52,
    margen = 0.04,
    acuerdo_representaciones = 0.60,
    conflicto_visual = 0.40,
    familias_a_favor_benign = 2,
    familias_a_favor_malignant = 2,
    balance_votos_visuales = 0,
    familia_dominante = "empate_visual",
    tipo_conflicto_visual = "coherencia_media",
    n_representaciones = 4,
    stringsAsFactors = FALSE
  )
  out <- aplicar_politica_coherencia_visual_controlada(pred)
  expect_equal(out$zona_decision, "frontera_revision")
  expect_equal(out$motivo_decision, "empate_visual_entre_representaciones")
})
