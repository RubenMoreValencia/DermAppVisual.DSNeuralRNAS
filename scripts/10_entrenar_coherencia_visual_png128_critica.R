# Entrenamiento DermAppVisual.DSNeuralRNAS por coherencia visual critica
# Requiere haber creado previamente la base derivada PNG128.
# Esta ruta conserva el enfoque DSNeuralRNAS: integra evidencias visuales
# con prior metodologico, control de conflicto y frontera por coherencia alta sensible.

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
  usar_prior_visual = TRUE,
  prior_familias = c(
    color = 0.18,
    forma = 0.22,
    borde = 0.24,
    textura = 0.22,
    contraste = 0.14
  ),
  potencia_prior = 1,
  umbral_prob = 0.55,
  umbral_margen = 0.10,
  umbral_acuerdo = 0.60,
  politica_controlada = TRUE,
  politica_critica = TRUE,
  balance_minimo = 2,
  umbral_prob_estable = 0.62,
  umbral_margen_estable = 0.22,
  usar_regla_critica_o = TRUE,
  semilla = 123
)
