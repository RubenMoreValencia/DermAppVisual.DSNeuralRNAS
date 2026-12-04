# Copia los modelos locales hacia la carpeta limpia de despliegue.
# Ejecutar desde la raiz de DermAppVisual_shiny_deploy_v026 o ajustar ruta_origen.

ruta_origen <- "outputs_base_completa/modelos"
ruta_destino <- "modelos"
dir.create(ruta_destino, recursive = TRUE, showWarnings = FALSE)

archivos <- c(
  "modelo_dermappvisual_base_completa_png128_v021.rds",
  "modelo_dermappvisual_operativo_desbalance_v024.rds"
)

for (a in archivos) {
  origen <- file.path(ruta_origen, a)
  destino <- file.path(ruta_destino, a)
  if (!file.exists(origen)) {
    message("No se encontro: ", origen)
  } else {
    file.copy(origen, destino, overwrite = TRUE)
    message("Copiado: ", destino)
  }
}
