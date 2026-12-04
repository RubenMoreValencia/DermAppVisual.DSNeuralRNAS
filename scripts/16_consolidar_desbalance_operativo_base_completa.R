mensaje_tiempo <- function(...) {
  cat(format(Sys.time(), "%H:%M:%S"), "|", ..., "\n")
}

mensaje_tiempo("Consolidando perfil operativo DSNeuralRNAS post-desbalance v0.2.4...")

if (!exists("resultado_desbalance_gradual")) {
  ruta_rds <- "outputs_base_completa/modelos/resultado_control_desbalance_gradual_v023.rds"
  if (!file.exists(ruta_rds)) {
    stop("No existe resultado_desbalance_gradual ni el RDS: ", ruta_rds,
         "\nEjecute primero: source('scripts/15_control_desbalance_gradual_base_completa.R')")
  }
  mensaje_tiempo("Cargando resultado gradual desde RDS...")
  resultado_desbalance_gradual <- readRDS(ruta_rds)
}

resultado_operativo <- consolidar_desbalance_operativo_v024(
  resultado_desbalance_gradual,
  salida_dir = "outputs_base_completa",
  perfil_forzado = "auto"
)

mensaje_tiempo("Consolidacion operativa finalizada.")
mensaje_tiempo("Modelo operativo:", resultado_operativo$ruta_modelo)
mensaje_tiempo("Reporte:", resultado_operativo$ruta_reporte)
mensaje_tiempo("Politica operativa seleccionada:")
print(resultado_operativo$objeto_operativo$politica_operativa, row.names = FALSE)
mensaje_tiempo("Comparativo con score operativo:")
print(resultado_operativo$objeto_operativo$comparativo_score, row.names = FALSE)
