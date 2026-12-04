# Entrenamiento completo local DERM12345
# -----------------------------------------------------------------------------
# Ejecutar despues de verificar el modo rapido.

ruta_base_derm12345 <- Sys.getenv("DERMAPP_DERM12345_DIR", unset = "")

resultado_local_completo <- entrenar_derm12345_local(
  ruta_base = ruta_base_derm12345,
  salida_dir = "outputs",
  modo_rapido = FALSE,
  grilla_bloques = 4,
  umbral_prob = 0.55,
  umbral_margen = 0.10,
  semilla = 123
)
