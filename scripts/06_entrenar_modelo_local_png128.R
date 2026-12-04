# Entrenamiento local usando la base derivada PNG 128 x 128
# Primero ejecutar scripts/05_convertir_derm12345_png128.R

ruta_base_derm12345 <- Sys.getenv("DERMAPP_PNG128_DIR", unset = "")

resultado_local <- entrenar_derm12345_local(
  ruta_base = ruta_base_derm12345,
  salida_dir = "outputs",
  modo_rapido = TRUE,
  n_por_clase_rapido = 300,
  grilla_bloques = 4,
  tamano_trabajo = 128,
  umbral_prob = 0.55,
  umbral_margen = 0.10,
  semilla = 123
)
