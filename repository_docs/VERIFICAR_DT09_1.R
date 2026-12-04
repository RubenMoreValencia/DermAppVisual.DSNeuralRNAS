# DT09.1 - Control reproducible en RStudio. Ejecutar desde la raiz del paquete.
stopifnot(file.exists("DESCRIPTION"), dir.exists("R"), dir.exists("man"))
stopifnot(requireNamespace("devtools", quietly = TRUE))
stopifnot(requireNamespace("roxygen2", quietly = TRUE))
# Reconstituye las páginas Rd desde las fuentes, sin modificar los modelos.
roxygen2::roxygenise(package.dir = ".")
cat("TESTS\n")
resultado_test <- devtools::test(reporter = "summary")
cat("CHECK\n")
resultado_check <- devtools::check(document = FALSE, error_on = "never")
print(resultado_check)
cat("Revisar que el resumen final sea: 0 errors | 0 warnings | 0 notes\n")
