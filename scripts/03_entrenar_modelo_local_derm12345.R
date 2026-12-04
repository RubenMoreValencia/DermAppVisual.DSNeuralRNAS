# Entrenamiento local DERM12345 para DermAppVisual.DSNeuralRNAS
# -----------------------------------------------------------------------------
# Uso recomendado:
# 1) devtools::document()
# 2) devtools::load_all()
# 3) source("scripts/03_entrenar_modelo_local_derm12345.R")
#
# La ruta local esperada contiene:
# DERMAPP_DERM12345_DIR/<particion>
# DERMAPP_DERM12345_DIR/<particion>
# DERMAPP_DERM12345_DIR/<particion>
# y dentro carpetas por subclase.

ruta_base_derm12345 <- Sys.getenv("DERMAPP_DERM12345_DIR", unset = "")

# Para verificar rapido la funcionalidad, mantener TRUE.
# Para entrenar con todas las imagenes, cambiar a FALSE.
modo_rapido <- TRUE
n_por_clase_rapido <- 80

# Parametros iniciales del modelo exploratorio.
grilla_bloques <- 4
umbral_prob <- 0.55
umbral_margen <- 0.10
semilla <- 123

resultado_local <- entrenar_derm12345_local(
  ruta_base = ruta_base_derm12345,
  salida_dir = "outputs",
  modo_rapido = modo_rapido,
  n_por_clase_rapido = n_por_clase_rapido,
  grilla_bloques = grilla_bloques,
  umbral_prob = umbral_prob,
  umbral_margen = umbral_margen,
  semilla = semilla
)

# Objetos utiles en consola:
# resultado_local$metricas_test$global
# resultado_local$metricas_test$por_clase
# head(resultado_local$decision_test)
# table(resultado_local$decision_test$zona_decision)
