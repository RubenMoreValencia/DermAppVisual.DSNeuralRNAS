test_that("redimensionar_imagen_rgb genera 128x128", {
  img <- array(runif(20 * 30 * 3), dim = c(20, 30, 3))
  out <- redimensionar_imagen_rgb(img, alto = 128, ancho = 128)
  expect_equal(dim(out), c(128, 128, 3))
})

test_that("unir_filas_matriz_visual tolera columnas diferentes", {
  f1 <- data.frame(id_imagen = "a", x = 1)
  f2 <- data.frame(id_imagen = "b", error_lectura = "fallo")
  out <- DermAppVisual.DSNeuralRNAS:::unir_filas_matriz_visual(list(f1, f2))
  expect_equal(nrow(out), 2)
  expect_true(all(c("x", "error_lectura") %in% names(out)))
})
