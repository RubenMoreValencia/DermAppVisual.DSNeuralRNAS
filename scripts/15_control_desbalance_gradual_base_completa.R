# Control gradual de desbalance malignant sobre base completa PNG128
# DermAppVisual.DSNeuralRNAS v0.2.3

mensaje_tiempo <- function(...) {
  cat(format(Sys.time(), "%H:%M:%S"), "|", ..., "\n")
}

if (!exists("resultado_base_completa")) {
  ruta_rds <- "outputs_base_completa/modelos/resultado_analisis_base_completa_v021.rds"
  if (file.exists(ruta_rds)) {
    mensaje_tiempo("Cargando resultado base completa v0.2.1 desde RDS...")
    resultado_base_completa <- readRDS(ruta_rds)
  } else {
    mensaje_tiempo("No existe resultado_base_completa. Ejecutando analisis base completa...")
    source("scripts/13_analizar_base_completa_png128.R")
  }
}

mensaje_tiempo("Aplicando control gradual DSNeuralRNAS para desbalance malignant v0.2.3...")
resultado_desbalance_gradual <- ejecutar_control_desbalance_gradual_base_completa(resultado_base_completa)

mensaje_tiempo("Control gradual finalizado.")
mensaje_tiempo("Comparativo test:")
print(resultado_desbalance_gradual$comparativo_gradual_test)

mensaje_tiempo("Politica sensible:")
print(resultado_desbalance_gradual$politicas$sensible)
mensaje_tiempo("Politica balanceada:")
print(resultado_desbalance_gradual$politicas$balanceado)
mensaje_tiempo("Politica estricta:")
print(resultado_desbalance_gradual$politicas$estricto)
