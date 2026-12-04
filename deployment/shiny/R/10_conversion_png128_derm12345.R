#' Convertir base local DERM12345 a PNG 128 x 128
#'
#' Crea una base derivada, normalizada y liviana en PNG 128 x 128, conservando
#' la estructura de carpetas, split y subclases. No reemplaza los JPEG originales.
#'
#' @param ruta_base Carpeta local original con `derm12345_train_part_1`,
#' `derm12345_train_part_2` y `derm12345_test`.
#' @param ruta_salida Carpeta de salida para la base derivada PNG.
#' @param tamano Tamaño final cuadrado. Por defecto 128.
#' @param conservar_aspecto Si `TRUE`, preserva proporcion y agrega relleno.
#' @param sobrescribir Si `TRUE`, vuelve a escribir PNG existentes.
#' @param mostrar_progreso Si `TRUE`, muestra avance en consola.
#' @param progreso_cada Frecuencia de mensajes.
#' @return Data frame con metadata de conversion.
#' @export
convertir_base_local_derm12345_png128 <- function(ruta_base,
                                                  ruta_salida,
                                                  tamano = 128,
                                                  conservar_aspecto = TRUE,
                                                  sobrescribir = FALSE,
                                                  mostrar_progreso = TRUE,
                                                  progreso_cada = 50) {
  metadata <- crear_metadata_local_derm12345(ruta_base)
  if (nrow(metadata) == 0) stop("No hay imagenes para convertir.", call. = FALSE)
  dir.create(ruta_salida, recursive = TRUE, showWarnings = FALSE)

  tiempo_inicio <- Sys.time()
  errores <- 0L
  rutas_png <- character(nrow(metadata))
  estado <- character(nrow(metadata))

  if (isTRUE(mostrar_progreso)) {
    message(format(Sys.time(), "%H:%M:%S"), " | Iniciando conversion PNG ", tamano, "x", tamano,
            ": ", nrow(metadata), " imagenes.")
  }

  for (i in seq_len(nrow(metadata))) {
    rel_dir <- file.path(metadata$carpeta_origen[i], metadata$subclase[i])
    nombre_png <- paste0(tools::file_path_sans_ext(metadata$archivo[i]), ".png")
    ruta_png <- file.path(ruta_salida, rel_dir, nombre_png)
    rutas_png[i] <- ruta_png

    if (file.exists(ruta_png) && !isTRUE(sobrescribir)) {
      estado[i] <- "existente"
    } else {
      ok <- tryCatch({
        img <- leer_imagen_rgb(metadata$ruta[i])
        img <- redimensionar_imagen_rgb(img, alto = tamano, ancho = tamano, conservar_aspecto = conservar_aspecto)
        guardar_png_rgb(img, ruta_png)
        TRUE
      }, error = function(e) {
        errores <<- errores + 1L
        estado[i] <<- paste0("error: ", conditionMessage(e))
        FALSE
      })
      if (isTRUE(ok)) estado[i] <- "convertida"
    }

    if (isTRUE(mostrar_progreso) && (i %% progreso_cada == 0L || i == nrow(metadata))) {
      transcurrido <- round(as.numeric(difftime(Sys.time(), tiempo_inicio, units = "secs")), 1)
      message(format(Sys.time(), "%H:%M:%S"), " | conversion PNG128: ", i, "/", nrow(metadata),
              " (", round(100 * i / nrow(metadata), 1), "%). Tiempo: ", transcurrido,
              " s. Errores: ", errores, ".")
    }
  }

  salida <- metadata
  salida$ruta_original <- salida$ruta
  salida$ruta_png128 <- rutas_png
  salida$ruta <- rutas_png
  salida$estado_conversion <- estado
  salida$tamano_derivado <- paste0(tamano, "x", tamano)

  dir.create(file.path(ruta_salida, "_metadata"), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(salida, file.path(ruta_salida, "_metadata", "metadata_png128.csv"), row.names = FALSE)

  if (isTRUE(mostrar_progreso)) {
    message(format(Sys.time(), "%H:%M:%S"), " | Finalizo conversion PNG128. Errores: ", errores,
            ". Metadata: ", file.path(ruta_salida, "_metadata", "metadata_png128.csv"))
  }
  invisible(salida)
}
