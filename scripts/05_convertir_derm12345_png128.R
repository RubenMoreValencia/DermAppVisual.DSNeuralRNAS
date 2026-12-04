# Conversion local DERM12345 a base derivada PNG 128 x 128
# Mantiene los JPEG originales intactos.

ruta_base_derm12345 <- Sys.getenv("DERMAPP_DERM12345_DIR", unset = "")
ruta_salida_png128 <- Sys.getenv("DERMAPP_PNG128_DIR", unset = "")

metadata_png128 <- convertir_base_local_derm12345_png128(
  ruta_base = ruta_base_derm12345,
  ruta_salida = ruta_salida_png128,
  tamano = 128,
  conservar_aspecto = TRUE,
  sobrescribir = FALSE,
  mostrar_progreso = TRUE,
  progreso_cada = 50
)

cat("\nConversion finalizada.\n")
cat("Base derivada:", ruta_salida_png128, "\n")
cat("Registros:", nrow(metadata_png128), "\n")
print(table(metadata_png128$split, metadata_png128$clase_binaria, useNA = "ifany"))
