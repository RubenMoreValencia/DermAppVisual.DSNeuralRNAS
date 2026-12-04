#' Extraer rasgos RGB globales
#'
#' Calcula medidas compactas de color, brillo, contraste y saturación aproximada.
#'
#' @param imagen Arreglo RGB alto x ancho x 3.
#' @return Lista nombrada de rasgos numéricos.
#' @export
extraer_rgb_global <- function(imagen) {
  img <- normalizar_imagen_rgb(imagen)
  r <- as.numeric(img[, , 1]); g <- as.numeric(img[, , 2]); b <- as.numeric(img[, , 3])
  brillo <- (r + g + b) / 3
  max_rgb <- pmax(r, g, b)
  min_rgb <- pmin(r, g, b)
  saturacion <- ifelse(max_rgb == 0, 0, (max_rgb - min_rgb) / max_rgb)

  list(
    rgb_r_media = mean(r), rgb_g_media = mean(g), rgb_b_media = mean(b),
    rgb_r_sd = stats::sd(r), rgb_g_sd = stats::sd(g), rgb_b_sd = stats::sd(b),
    rgb_r_min = min(r), rgb_g_min = min(g), rgb_b_min = min(b),
    rgb_r_max = max(r), rgb_g_max = max(g), rgb_b_max = max(b),
    brillo_media = mean(brillo), brillo_sd = stats::sd(brillo),
    brillo_p25 = as.numeric(stats::quantile(brillo, 0.25, na.rm = TRUE)),
    brillo_p75 = as.numeric(stats::quantile(brillo, 0.75, na.rm = TRUE)),
    contraste_brillo = max(brillo) - min(brillo),
    saturacion_media = mean(saturacion), saturacion_sd = stats::sd(saturacion),
    diferencia_rg = mean(abs(r - g)), diferencia_rb = mean(abs(r - b)), diferencia_gb = mean(abs(g - b)),
    proporcion_r = mean(r / (r + g + b + 1e-8)),
    proporcion_g = mean(g / (r + g + b + 1e-8)),
    proporcion_b = mean(b / (r + g + b + 1e-8))
  )
}

#' Extraer rasgos RGB por bloques espaciales
#'
#' Divide la imagen en una grilla y calcula brillo medio y variabilidad por bloque.
#'
#' @param imagen Arreglo RGB alto x ancho x 3.
#' @param grilla Número de divisiones por eje. `4` produce 16 bloques.
#' @return Lista nombrada de rasgos por bloque y asimetría simple.
#' @export
extraer_bloques_rgb <- function(imagen, grilla = 4) {
  img <- normalizar_imagen_rgb(imagen)
  alto <- dim(img)[1]; ancho <- dim(img)[2]
  filas <- cut(seq_len(alto), breaks = grilla, labels = FALSE)
  cols <- cut(seq_len(ancho), breaks = grilla, labels = FALSE)
  brillo <- apply(img, c(1, 2), mean)

  salida <- list()
  for (i in seq_len(grilla)) {
    for (j in seq_len(grilla)) {
      bloque <- brillo[filas == i, cols == j, drop = FALSE]
      nombre <- paste0("bloque_", i, "_", j)
      salida[[paste0(nombre, "_brillo_media")]] <- mean(bloque)
      salida[[paste0(nombre, "_brillo_sd")]] <- stats::sd(as.numeric(bloque))
    }
  }

  izquierda <- brillo[, seq_len(floor(ancho / 2)), drop = FALSE]
  derecha <- brillo[, (floor(ancho / 2) + 1):ancho, drop = FALSE]
  arriba <- brillo[seq_len(floor(alto / 2)), , drop = FALSE]
  abajo <- brillo[(floor(alto / 2) + 1):alto, , drop = FALSE]

  salida$asimetria_izq_der <- abs(mean(izquierda) - mean(derecha))
  salida$asimetria_arr_abj <- abs(mean(arriba) - mean(abajo))
  salida$variabilidad_bloques <- stats::sd(unlist(salida[grepl("brillo_media$", names(salida))]))
  salida
}

#' Extraer rasgos visuales de una imagen
#'
#' Integra rasgos globales RGB y rasgos espaciales por bloques.
#'
#' @param imagen Arreglo RGB.
#' @param grilla_bloques Número de divisiones por eje para bloques.
#' @return Data frame de una fila con rasgos visuales.
#' @export
extraer_rasgos_imagen <- function(imagen, grilla_bloques = 4) {
  rasgos <- c(extraer_rgb_global(imagen), extraer_bloques_rgb(imagen, grilla = grilla_bloques))
  rasgos <- lapply(rasgos, function(x) ifelse(is.na(x) | !is.finite(x), 0, x))
  as.data.frame(rasgos, check.names = FALSE)
}

#' Construir matriz visual desde imágenes
#'
#' Lee rutas de imágenes y construye una matriz de rasgos visuales compactos.
#'
#' @param datos Data frame con columnas `ruta` y, opcionalmente, `id_imagen`, `label`, `clase_binaria`, `split`.
#' @param grilla_bloques Número de divisiones por eje para bloques.
#' @param continuar_con_error Si `TRUE`, registra filas con error como `NA`; si `FALSE`, detiene el flujo.
#' @param tamano_trabajo Tamaño opcional para redimensionar en memoria antes de extraer rasgos. Use `128` para 128 x 128.
#' @param conservar_aspecto Si `TRUE`, conserva proporcion al redimensionar y agrega relleno.
#' @param mostrar_progreso Si `TRUE`, imprime mensajes de avance durante la lectura y extraccion de rasgos.
#' @param progreso_cada Frecuencia de reporte. Si es `NULL`, se calcula automaticamente segun el tamano.
#' @param nombre_etapa Texto breve para identificar la etapa mostrada en consola.
#' @return Data frame con identificadores, etiquetas y rasgos visuales.
#' @export
construir_matriz_visual <- function(datos,
                                    grilla_bloques = 4,
                                    continuar_con_error = TRUE,
                                    tamano_trabajo = 128,
                                    conservar_aspecto = TRUE,
                                    mostrar_progreso = FALSE,
                                    progreso_cada = NULL,
                                    nombre_etapa = "matriz visual") {
  validar_columnas(datos, "ruta", "datos")
  n <- nrow(datos)
  filas <- vector("list", n)
  errores_lectura <- 0L
  tiempo_inicio <- Sys.time()

  if (is.null(progreso_cada)) {
    progreso_cada <- if (n <= 100) 10L else max(10L, floor(n / 20L))
  }
  progreso_cada <- max(1L, as.integer(progreso_cada))

  if (isTRUE(mostrar_progreso)) {
    message(format(Sys.time(), "%H:%M:%S"), " | Iniciando ", nombre_etapa, ": ", n, " imagenes.")
  }

  for (i in seq_len(n)) {
    fila_base <- data.frame(
      id_imagen = if ("id_imagen" %in% names(datos)) datos$id_imagen[i] else paste0("img_", i),
      ruta = datos$ruta[i],
      label = if ("label" %in% names(datos)) datos$label[i] else NA_character_,
      clase_binaria = if ("clase_binaria" %in% names(datos)) datos$clase_binaria[i] else NA_character_,
      split = if ("split" %in% names(datos)) datos$split[i] else NA_character_,
      stringsAsFactors = FALSE
    )

    rasgos <- tryCatch({
      img <- leer_imagen_rgb(datos$ruta[i])
      if (!is.null(tamano_trabajo)) {
        img <- redimensionar_imagen_rgb(
          img,
          alto = tamano_trabajo,
          ancho = tamano_trabajo,
          conservar_aspecto = conservar_aspecto
        )
      }
      extraer_rasgos_imagen(img, grilla_bloques = grilla_bloques)
    }, error = function(e) {
      if (!continuar_con_error) stop(e)
      errores_lectura <<- errores_lectura + 1L
      data.frame(error_lectura = conditionMessage(e), stringsAsFactors = FALSE)
    })

    filas[[i]] <- cbind(fila_base, rasgos)

    if (isTRUE(mostrar_progreso) && (i %% progreso_cada == 0L || i == n)) {
      porcentaje <- round(100 * i / n, 1)
      transcurrido <- round(as.numeric(difftime(Sys.time(), tiempo_inicio, units = "secs")), 1)
      message(
        format(Sys.time(), "%H:%M:%S"), " | ", nombre_etapa, ": ",
        i, "/", n, " imagenes (", porcentaje, "%). ",
        "Tiempo: ", transcurrido, " s. Errores lectura: ", errores_lectura, "."
      )
    }
  }

  salida <- unir_filas_matriz_visual(filas)
  rownames(salida) <- NULL

  if (isTRUE(mostrar_progreso)) {
    transcurrido_total <- round(as.numeric(difftime(Sys.time(), tiempo_inicio, units = "secs")), 1)
    message(
      format(Sys.time(), "%H:%M:%S"), " | Finalizo ", nombre_etapa,
      ". Filas: ", nrow(salida), ". Tiempo total: ", transcurrido_total,
      " s. Errores lectura: ", errores_lectura, "."
    )
  }

  salida
}


#' Unir filas de matriz visual tolerando errores de lectura
#'
#' @param filas Lista de data.frames posiblemente con columnas diferentes.
#' @return Data frame unificado con columnas completas.
#' @keywords internal
unir_filas_matriz_visual <- function(filas) {
  filas <- filas[!vapply(filas, is.null, logical(1))]
  if (length(filas) == 0) return(data.frame())
  columnas <- unique(unlist(lapply(filas, names), use.names = FALSE))
  filas2 <- lapply(filas, function(f) {
    faltantes <- setdiff(columnas, names(f))
    for (nm in faltantes) f[[nm]] <- NA
    f[, columnas, drop = FALSE]
  })
  do.call(rbind, filas2)
}
