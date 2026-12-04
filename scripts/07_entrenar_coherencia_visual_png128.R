# Entrenamiento DermAppVisual.DSNeuralRNAS por matriz de coherencia visual
# Base recomendada: PNG 128 x 128 derivada desde DERM12345.

ruta_base_derm12345 <- Sys.getenv("DERMAPP_PNG128_DIR", unset = "")
salida_dir <- "outputs"
modo_rapido <- TRUE
n_por_clase_rapido <- 300
grilla_bloques <- 4

tamano_trabajo <- NULL
umbral_prob <- 0.55
umbral_margen <- 0.10
umbral_acuerdo <- 0.60

resultado_coherencia <- entrenar_derm12345_coherencia_visual(
  ruta_base = ruta_base_derm12345,
  salida_dir = salida_dir,
  modo_rapido = modo_rapido,
  n_por_clase_rapido = n_por_clase_rapido,
  grilla_bloques = grilla_bloques,
  tamano_trabajo = tamano_trabajo,
  umbral_prob = umbral_prob,
  umbral_margen = umbral_margen,
  umbral_acuerdo = umbral_acuerdo,
  semilla = 123
)
