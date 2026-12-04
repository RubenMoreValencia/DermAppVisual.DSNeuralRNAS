test_that("familias de representacion visual se construyen", {
  datos <- data.frame(
    id_imagen = paste0("img", 1:4),
    clase_binaria = c("benign", "benign", "malignant", "malignant"),
    split = "train",
    rgb_r_media = c(0.2, 0.22, 0.7, 0.72),
    rgb_g_media = c(0.3, 0.31, 0.5, 0.51),
    rgb_b_media = c(0.4, 0.41, 0.2, 0.21),
    brillo_media = c(0.3, 0.31, 0.55, 0.56),
    saturacion_media = c(0.2, 0.22, 0.5, 0.52),
    asimetria_izq_der = c(0.01, 0.02, 0.20, 0.22),
    asimetria_arr_abj = c(0.02, 0.02, 0.18, 0.19),
    bloque_1_1_brillo_media = c(0.2, 0.21, 0.6, 0.61),
    bloque_4_4_brillo_media = c(0.25, 0.26, 0.55, 0.56),
    variabilidad_bloques = c(0.01, 0.02, 0.15, 0.16),
    contraste_brillo = c(0.1, 0.11, 0.4, 0.41)
  )
  familias <- obtener_familias_representacion_visual(datos)
  expect_true(length(familias) >= 3)
  expect_true("color" %in% names(familias))
})

test_that("modelo de coherencia visual entrena y predice", {
  datos <- data.frame(
    id_imagen = paste0("img", 1:8),
    clase_binaria = rep(c("benign", "malignant"), each = 4),
    split = "train",
    rgb_r_media = c(0.2, 0.21, 0.22, 0.23, 0.7, 0.71, 0.72, 0.73),
    rgb_g_media = c(0.3, 0.31, 0.30, 0.32, 0.5, 0.51, 0.50, 0.52),
    rgb_b_media = c(0.4, 0.41, 0.39, 0.42, 0.2, 0.21, 0.22, 0.23),
    brillo_media = c(0.3, 0.31, 0.32, 0.33, 0.55, 0.56, 0.57, 0.58),
    saturacion_media = c(0.2, 0.21, 0.22, 0.23, 0.5, 0.51, 0.52, 0.53),
    asimetria_izq_der = c(0.01, 0.02, 0.02, 0.03, 0.20, 0.21, 0.22, 0.23),
    asimetria_arr_abj = c(0.02, 0.02, 0.03, 0.03, 0.18, 0.19, 0.20, 0.21),
    bloque_1_1_brillo_media = c(0.2, 0.21, 0.22, 0.23, 0.6, 0.61, 0.62, 0.63),
    bloque_4_4_brillo_media = c(0.25, 0.26, 0.27, 0.28, 0.55, 0.56, 0.57, 0.58),
    bloque_1_1_brillo_sd = c(0.01, 0.02, 0.02, 0.01, 0.11, 0.12, 0.11, 0.13),
    bloque_4_4_brillo_sd = c(0.01, 0.02, 0.02, 0.01, 0.10, 0.11, 0.12, 0.13),
    variabilidad_bloques = c(0.01, 0.02, 0.02, 0.03, 0.15, 0.16, 0.17, 0.18),
    contraste_brillo = c(0.1, 0.11, 0.10, 0.12, 0.4, 0.41, 0.42, 0.43)
  )
  modelo <- entrenar_coherencia_visual_ds(datos)
  pred <- predecir_coherencia_visual_ds(modelo, datos)
  dec <- aplicar_politica_coherencia_visual(pred)
  expect_s3_class(modelo, "modelo_coherencia_visual_ds")
  expect_equal(nrow(pred), nrow(datos))
  expect_true(all(c("coherencia_benign", "coherencia_malignant", "acuerdo_representaciones") %in% names(pred)))
  expect_true(all(dec$zona_decision %in% c("decision_aceptada", "frontera_revision")))
})
