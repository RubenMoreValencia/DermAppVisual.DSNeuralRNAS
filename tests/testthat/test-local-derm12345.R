test_that("tabla taxonomica DERM12345 tiene 40 subclases", {
  tax <- tabla_taxonomia_derm12345()
  expect_equal(nrow(tax), 40)
  expect_true(all(c("benign", "malignant", "indeterminate") %in% unique(tax$clase_binaria)))
})

test_that("mapeo de subclases locales funciona con etiquetas clave", {
  datos <- data.frame(subclase = c("bcc", "mel", "ak", "jd", "Seborrheic Keratosis"), stringsAsFactors = FALSE)
  salida <- mapear_subclases_derm12345(datos)
  expect_equal(salida$clase_binaria[1], "malignant")
  expect_equal(salida$clase_binaria[2], "malignant")
  expect_equal(salida$clase_binaria[3], "indeterminate")
  expect_equal(salida$clase_binaria[4], "benign")
  expect_equal(salida$clase_binaria[5], "benign")
})
