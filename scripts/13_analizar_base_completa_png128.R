# Analisis de base completa PNG 128x128 - DermAppVisual.DSNeuralRNAS v0.2.1
# Requiere haber convertido antes DERM12345 a PNG 128x128.

ruta_base_png128 <- Sys.getenv("DERMAPP_PNG128_DIR", unset = "")
salida_dir <- "outputs_base_completa"

resultado_base_completa <- ejecutar_analisis_base_completa_png128(
  ruta_base_png128 = ruta_base_png128,
  salida_dir = salida_dir,
  grilla_bloques = 4,
  tamano_trabajo = NULL,
  semilla = 123,
  grilla_prob_estable = seq(0.56, 0.68, by = 0.02),
  grilla_margen_estable = seq(0.16, 0.30, by = 0.02),
  accuracy_min_prudente = 0.85,
  cobertura_min_prudente = 0.30,
  frontera_max_prudente = 0.70,
  accuracy_min_balanceada = 0.82,
  cobertura_min_balanceada = 0.50,
  frontera_max_balanceada = 0.65
)

# Consultas sugeridas al finalizar:
# resultado_base_completa$objeto_base_completa$comparativo_politicas_test
# resultado_base_completa$objeto_base_completa$politica_prudente
# resultado_base_completa$objeto_base_completa$politica_balanceada
# resultado_base_completa$objeto_base_completa$pesos_familias
# resultado_base_completa$resumen_ejecucion
