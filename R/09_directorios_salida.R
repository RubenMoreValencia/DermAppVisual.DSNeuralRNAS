#' Crear directorios de salida del flujo visual
#'
#' Crea, si no existen, las carpetas internas requeridas por los scripts de
#' entrenamiento local: matrices, modelos, metricas, frontera, ADTR y reportes.
#'
#' @param salida_dir Carpeta principal de salidas. Por defecto, `outputs`.
#' @return Vector invisible con las rutas creadas o verificadas.
#' @keywords internal
crear_directorios_salida <- function(salida_dir = "outputs") {
  if (!is.character(salida_dir) || length(salida_dir) != 1 || is.na(salida_dir) || salida_dir == "") {
    stop("salida_dir debe ser una ruta de carpeta valida.", call. = FALSE)
  }

  subdirectorios <- c(
    "matrices",
    "modelos",
    "metricas",
    "frontera",
    "adtr",
    "reportes"
  )

  rutas <- file.path(salida_dir, subdirectorios)
  for (ruta in rutas) {
    dir.create(ruta, recursive = TRUE, showWarnings = FALSE)
  }

  invisible(rutas)
}
