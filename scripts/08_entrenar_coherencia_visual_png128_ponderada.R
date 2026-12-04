# Entrenamiento DermAppVisual.DSNeuralRNAS por coherencia visual ponderada
# Requiere haber creado previamente la base derivada PNG128.

ruta_base_derm12345_png128 <- Sys.getenv("DERMAPP_PNG128_DIR", unset = "")

resultado_coherencia <- entrenar_derm12345_coherencia_visual(
  ruta_base = ruta_base_derm12345_png128,
  salida_dir = "outputs",
  modo_rapido = TRUE,
  n_por_clase_rapido = 300,
  grilla_bloques = 4,
  tamano_trabajo = NULL,
  ponderar_familias = TRUE,
  metodo_ponderacion = "macro_f1",
  potencia_ponderacion = 2,
  peso_min_familia = 0.05,
  umbral_prob = 0.55,
  umbral_margen = 0.10,
  umbral_acuerdo = 0.60,
  semilla = 123
)
