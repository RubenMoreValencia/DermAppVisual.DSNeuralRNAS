# Lanzar App Shiny operativa DermAppVisual.DSNeuralRNAS v0.2.5.1
# Requiere haber generado previamente los modelos RDS en outputs_base_completa/modelos/

if (!requireNamespace("shiny", quietly = TRUE)) {
  stop("Instale el paquete 'shiny' para ejecutar la App.", call. = FALSE)
}

ruta_app <- if (file.exists("app/app.R")) {
  "app"
} else if (file.exists(file.path("..", "app", "app.R"))) {
  file.path("..", "app")
} else {
  stop("No se encontro app/app.R. Ejecute este script desde la raiz del paquete.", call. = FALSE)
}

cat(format(Sys.time(), "%H:%M:%S"), "| Lanzando App desde:", normalizePath(ruta_app, winslash = "/"), "\n")
cat(format(Sys.time(), "%H:%M:%S"), "| Directorio actual:", getwd(), "\n")
shiny::runApp(ruta_app, launch.browser = TRUE)
