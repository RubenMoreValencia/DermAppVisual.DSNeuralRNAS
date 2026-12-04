# Validacion minima DermAppVisual.DSNeuralRNAS

archivos_requeridos <- c(
  "outputs/matrices/matriz_visual_demo.csv",
  "outputs/matrices/matriz_coherencia_visual_demo.csv",
  "outputs/metricas/metricas_globales_demo.csv",
  "outputs/frontera/politica_adaptativa_demo.csv",
  "outputs/adtr/trazabilidad_adtr_demo.csv",
  "outputs/reportes/reporte_tecnico_dermappvisual.md"
)

faltantes <- archivos_requeridos[!file.exists(archivos_requeridos)]
if (length(faltantes) > 0) {
  stop("Faltan salidas requeridas: ", paste(faltantes, collapse = ", "), call. = FALSE)
}

met <- utils::read.csv("outputs/metricas/metricas_globales_demo.csv")
if (!all(c("accuracy", "macro_f1", "balanced_accuracy") %in% names(met))) {
  stop("Las metricas globales no contienen columnas esperadas.", call. = FALSE)
}

message("Validacion minima superada.")
