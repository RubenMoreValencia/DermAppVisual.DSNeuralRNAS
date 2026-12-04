# DermAppVisual.DSNeuralRNAS v0.2.2
# Control sensible a desbalance y falsos positivos hacia malignant.

log_msg <- function(...) message(format(Sys.time(), "%H:%M:%S"), " | ", ...)

if (!exists("resultado_base_completa")) {
  ruta_resultado <- file.path("outputs_base_completa", "modelos", "resultado_analisis_base_completa_v021.rds")
  if (!file.exists(ruta_resultado)) {
    stop("No existe resultado_base_completa en memoria ni archivo: ", ruta_resultado,
         "\nEjecute primero scripts/13_analizar_base_completa_png128.R", call. = FALSE)
  }
  log_msg("Cargando resultado base completa v0.2.1 desde RDS...")
  resultado_base_completa <- readRDS(ruta_resultado)
}

log_msg("Aplicando control DSNeuralRNAS sensible a desbalance malignant v0.2.2...")
resultado_desbalance <- ejecutar_control_desbalance_base_completa(
  resultado_base_completa = resultado_base_completa,
  salida_dir = "outputs_base_completa"
)

log_msg("Control de desbalance finalizado.")
log_msg("Politica seleccionada:")
print(resultado_desbalance$politica_desbalance)
log_msg("Comparativo test:")
print(resultado_desbalance$comparativo_desbalance_test)
log_msg("Zonas test desbalance:")
print(table(resultado_desbalance$decision_test_desbalance$zona_decision))
log_msg("Control malignant en aceptadas:")
print(table(resultado_desbalance$decision_test_desbalance$control_desbalance_malignant,
            resultado_desbalance$decision_test_desbalance$zona_decision))
