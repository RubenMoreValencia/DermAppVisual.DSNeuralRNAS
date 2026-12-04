test_that("calcular_pesos_familias_visual_ds normaliza pesos", {
  metricas <- data.frame(
    familia_visual = c("color", "borde", "textura"),
    macro_f1 = c(0.70, 0.80, 0.75),
    stringsAsFactors = FALSE
  )
  pesos <- calcular_pesos_familias_visual_ds(metricas)
  expect_equal(sum(pesos), 1, tolerance = 1e-8)
  expect_true(pesos[["borde"]] > pesos[["color"]])
})

test_that("prediccion de coherencia incluye columnas de conflicto visual", {
  datos <- data.frame(
    id_imagen = paste0("img", 1:8),
    clase_binaria = rep(c("benign", "malignant"), each = 4),
    rgb_r_media = c(0.2, 0.21, 0.22, 0.23, 0.8, 0.81, 0.82, 0.83),
    rgb_g_media = c(0.2, 0.20, 0.19, 0.21, 0.7, 0.71, 0.72, 0.73),
    brillo_media = c(0.2, 0.21, 0.22, 0.23, 0.75, 0.76, 0.77, 0.78),
    borde_intensidad = c(0.1, 0.11, 0.12, 0.13, 0.6, 0.61, 0.62, 0.63),
    textura_sd = c(0.1, 0.11, 0.1, 0.12, 0.5, 0.51, 0.52, 0.53),
    contraste_brillo = c(0.1, 0.1, 0.11, 0.12, 0.4, 0.41, 0.42, 0.43),
    asimetria_izq_der = c(0.1, 0.12, 0.11, 0.12, 0.4, 0.42, 0.41, 0.43),
    stringsAsFactors = FALSE
  )
  modelo <- entrenar_coherencia_visual_ds(datos)
  pred <- predecir_coherencia_visual_ds(modelo, datos)
  expect_true(all(c("familias_a_favor_benign", "familias_a_favor_malignant", "tipo_conflicto_visual") %in% names(pred)))
})
