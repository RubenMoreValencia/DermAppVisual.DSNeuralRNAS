#' Validar que un objeto tenga columnas requeridas
#'
#' @param datos Data frame a validar.
#' @param columnas Vector de nombres de columnas requeridas.
#' @param nombre_objeto Nombre usado en mensajes de error.
#' @return `TRUE` de forma invisible si la validación pasa.
#' @keywords internal
validar_columnas <- function(datos, columnas, nombre_objeto = "datos") {
  if (!is.data.frame(datos)) {
    stop(nombre_objeto, " debe ser un data.frame.", call. = FALSE)
  }
  faltantes <- setdiff(columnas, names(datos))
  if (length(faltantes) > 0) {
    stop(
      nombre_objeto, " no contiene columnas requeridas: ",
      paste(faltantes, collapse = ", "),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

#' Normalizar nombre de columna o valor textual
#'
#' @param x Vector de texto.
#' @return Vector normalizado en minúsculas, sin espacios duplicados y con guion bajo.
#' @keywords internal
normalizar_texto_ds <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- gsub("[^a-z0-9]+", "_", x)
  x <- gsub("_+", "_", x)
  gsub("^_|_$", "", x)
}

#' Buscar columna por candidatos flexibles
#'
#' @param datos Data frame.
#' @param candidatos Nombres candidatos.
#' @return Nombre real de columna o `NA_character_`.
#' @keywords internal
buscar_columna <- function(datos, candidatos) {
  nombres_norm <- normalizar_texto_ds(names(datos))
  candidatos_norm <- normalizar_texto_ds(candidatos)
  pos <- match(candidatos_norm, nombres_norm)
  pos <- pos[!is.na(pos)]
  if (length(pos) == 0) return(NA_character_)
  names(datos)[pos[1]]
}

#' Normalizar columnas numéricas por escala z
#'
#' @param datos Data frame con columnas numéricas.
#' @param excluir Columnas que no deben normalizarse.
#' @return Data frame con columnas numéricas normalizadas y atributos de centro/escala.
#' @keywords internal
normalizar_columnas_numericas <- function(datos, excluir = character()) {
  salida <- datos
  columnas <- setdiff(names(salida), excluir)
  columnas <- columnas[vapply(salida[columnas], is.numeric, logical(1))]

  if (length(columnas) == 0) {
    attr(salida, "centros") <- numeric(0)
    attr(salida, "escalas") <- numeric(0)
    return(salida)
  }

  centros <- vapply(salida[columnas], mean, numeric(1), na.rm = TRUE)
  escalas <- vapply(salida[columnas], stats::sd, numeric(1), na.rm = TRUE)
  escalas[is.na(escalas) | escalas == 0] <- 1

  for (col in columnas) {
    salida[[col]] <- (salida[[col]] - centros[[col]]) / escalas[[col]]
  }

  attr(salida, "centros") <- centros
  attr(salida, "escalas") <- escalas
  salida
}

#' Aplicar normalización z aprendida
#'
#' @param datos Data frame con columnas numéricas.
#' @param centros Vector nombrado de centros.
#' @param escalas Vector nombrado de escalas.
#' @return Data frame normalizado en las columnas disponibles.
#' @keywords internal
aplicar_normalizacion_aprendida <- function(datos, centros, escalas) {
  salida <- datos
  columnas <- intersect(names(centros), names(salida))
  for (col in columnas) {
    escala <- escalas[[col]]
    if (is.na(escala) || escala == 0) escala <- 1
    salida[[col]] <- (salida[[col]] - centros[[col]]) / escala
  }
  salida
}

#' Calcular moda simple
#'
#' @param x Vector.
#' @return Valor más frecuente.
#' @keywords internal
moda_simple <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return(NA_character_)
  tab <- table(x)
  names(tab)[which.max(tab)]
}

#' Seleccionar columnas numéricas de rasgos
#'
#' @param datos Data frame.
#' @param excluir Columnas excluidas.
#' @return Vector con nombres de columnas numéricas.
#' @keywords internal
columnas_rasgos_numericos <- function(datos, excluir = c("id_imagen", "ruta", "label", "clase_binaria", "split")) {
  columnas <- setdiff(names(datos), excluir)
  columnas[vapply(datos[columnas], is.numeric, logical(1))]
}
