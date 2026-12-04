# Consolidacion DermAppVisual.DSNeuralRNAS v0.2.0
# Este script consolida el modelo de coherencia visual calibrado. Si no existe
# resultado_calibracion en memoria, ejecuta primero la calibracion v0.1.9.

if (!exists("resultado_calibracion")) {
  message(format(Sys.time(), "%H:%M:%S"), " | No existe resultado_calibracion en memoria. Ejecutando calibracion previa...")
  source("scripts/11_calibrar_coherencia_visual_png128.R")
}

message(format(Sys.time(), "%H:%M:%S"), " | Consolidando modelo de coherencia visual v0.2.0...")
resultado_consolidacion <- consolidar_modelo_coherencia_visual(
  resultado_calibracion,
  salida_dir = "outputs",
  nombre_modelo = "modelo_dermappvisual_coherencia_calibrada_v020.rds"
)

message(format(Sys.time(), "%H:%M:%S"), " | Consolidacion finalizada.")
message(format(Sys.time(), "%H:%M:%S"), " | Modelo consolidado: ", resultado_consolidacion$ruta_modelo)
message(format(Sys.time(), "%H:%M:%S"), " | Comparativo: ", resultado_consolidacion$ruta_comparativo)
message(format(Sys.time(), "%H:%M:%S"), " | Reporte: ", resultado_consolidacion$ruta_reporte)

message(format(Sys.time(), "%H:%M:%S"), " | Comparativo de politicas:")
print(resultado_consolidacion$objeto_consolidado$comparativo_politicas_test)
