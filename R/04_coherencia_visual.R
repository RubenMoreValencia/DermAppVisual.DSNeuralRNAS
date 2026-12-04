#' Construir matriz de coherencia visual
#'
#' Relaciona rasgos computacionales con familias visuales, comportamiento
#' observado por clase y una decisión metodológica inicial.
#'
#' @param matriz_visual Data frame con rasgos numéricos y columna de clase.
#' @param clase_col Nombre de la columna de clase binaria.
#' @param rasgos Vector opcional de rasgos a evaluar.
#' @return Data frame con matriz de coherencia visual inicial.
#' @export
construir_coherencia_visual <- function(matriz_visual,
                                        clase_col = "clase_binaria",
                                        rasgos = NULL) {
  validar_columnas(matriz_visual, clase_col, "matriz_visual")
  datos <- matriz_visual[matriz_visual[[clase_col]] %in% c("benign", "malignant"), , drop = FALSE]
  if (nrow(datos) == 0) stop("No hay casos benign/malignant para evaluar coherencia.", call. = FALSE)
  if (is.null(rasgos)) rasgos <- columnas_rasgos_numericos(datos)

  describir_familia <- function(nombre) {
    if (grepl("^rgb|^proporcion|^diferencia", nombre)) return("RGB global")
    if (grepl("brillo|contraste|saturacion", nombre)) return("brillo_contraste_saturacion")
    if (grepl("^bloque", nombre)) return("bloques_espaciales")
    if (grepl("asimetria", nombre)) return("asimetria_simple")
    if (grepl("variabilidad", nombre)) return("variabilidad_visual")
    "otros_rasgos"
  }

  salida <- lapply(rasgos, function(r) {
    x <- datos[[r]]
    y <- datos[[clase_col]]
    mb <- mean(x[y == "benign"], na.rm = TRUE)
    mm <- mean(x[y == "malignant"], na.rm = TRUE)
    sdb <- stats::sd(x[y == "benign"], na.rm = TRUE)
    sdm <- stats::sd(x[y == "malignant"], na.rm = TRUE)
    sp <- sqrt(mean(c(sdb^2, sdm^2), na.rm = TRUE))
    if (!is.finite(sp) || sp == 0) sp <- 1
    efecto <- abs(mm - mb) / sp
    coherencia <- if (efecto >= 0.80) "fuerte" else if (efecto >= 0.50) "moderada" else if (efecto >= 0.20) "debil" else "redundante_o_revision"
    decision <- if (coherencia %in% c("fuerte", "moderada")) "mantener" else if (coherencia == "debil") "combinar" else "revisar_o_descartar"

    data.frame(
      concepto_visual = describir_familia(r),
      familia_visual = describir_familia(r),
      rasgo_computacional = r,
      sentido_visual_esperado = "Rasgo visual compacto extraido desde imagen RGB.",
      media_benign = mb,
      media_malignant = mm,
      diferencia_absoluta = abs(mm - mb),
      efecto_estandarizado = efecto,
      comportamiento_observado = ifelse(mm > mb, "mayor_en_malignant", "mayor_en_benign"),
      coherencia_visual = coherencia,
      aporte_aprendizaje = ifelse(decision == "mantener", "separacion_observable", ifelse(decision == "combinar", "aporte_complementario", "aporte_incierto")),
      aporte_frontera = ifelse(efecto < 0.20, "posible_frontera_o_ruido", "posible_apoyo_a_decision"),
      decision_rasgo = decision,
      stringsAsFactors = FALSE
    )
  })

  do.call(rbind, salida)
}
