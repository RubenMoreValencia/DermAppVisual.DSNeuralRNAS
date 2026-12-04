#' Construir trazabilidad ADTR visual
#'
#' Organiza una tabla de lectura transformacional imagen-rasgo-modelo-política-decisión.
#'
#' @param decisiones Data frame con predicciones y zona de decisión.
#' @param matriz_visual Data frame opcional con rasgos visuales.
#' @param rasgos_clave Vector opcional de rasgos a conservar.
#' @return Data frame de trazabilidad.
#' @export
construir_trazabilidad_adtr_visual <- function(decisiones,
                                               matriz_visual = NULL,
                                               rasgos_clave = c("brillo_media", "contraste_brillo", "saturacion_media", "asimetria_izq_der")) {
  validar_columnas(decisiones, c("id_imagen", "clase_predicha", "prob_max", "margen", "zona_decision"), "decisiones")
  salida <- data.frame(
    id_imagen = decisiones$id_imagen,
    punto_referencial = paste0("imagen:", decisiones$id_imagen),
    sistema_observacion = "matriz_visual_rgb",
    sistema_aprendizaje = "modelo_visual_centroides",
    sistema_control = "politica_adaptativa_probabilidad_margen",
    clase_real = if ("clase_real" %in% names(decisiones)) decisiones$clase_real else NA_character_,
    clase_predicha = decisiones$clase_predicha,
    prob_max = decisiones$prob_max,
    margen = decisiones$margen,
    zona_decision = decisiones$zona_decision,
    motivo_decision = if ("motivo_decision" %in% names(decisiones)) decisiones$motivo_decision else NA_character_,
    lectura_adtr = ifelse(decisiones$zona_decision == "decision_aceptada", "trayectoria_estable", "trayectoria_en_frontera"),
    alcance = "exploratorio_no_clinico",
    stringsAsFactors = FALSE
  )

  if (!is.null(matriz_visual) && "id_imagen" %in% names(matriz_visual)) {
    rasgos_disponibles <- intersect(rasgos_clave, names(matriz_visual))
    if (length(rasgos_disponibles) > 0) {
      extra <- matriz_visual[, c("id_imagen", rasgos_disponibles), drop = FALSE]
      salida <- merge(salida, extra, by = "id_imagen", all.x = TRUE, sort = FALSE)
    }
  }
  salida
}

#' Generar reporte técnico visual
#'
#' Exporta un reporte Markdown simple con alcance, métricas y resumen de frontera.
#'
#' @param metricas Lista producida por `calcular_metricas_binarias()`.
#' @param decisiones Data frame con política adaptativa aplicada.
#' @param coherencia Data frame opcional de coherencia visual.
#' @param archivo Ruta del archivo Markdown de salida.
#' @return Ruta del archivo generado.
#' @export
generar_reporte_tecnico_visual <- function(metricas,
                                           decisiones,
                                           coherencia = NULL,
                                           archivo = "outputs/reportes/reporte_tecnico_dermappvisual.md") {
  dir.create(dirname(archivo), recursive = TRUE, showWarnings = FALSE)
  n_total <- nrow(decisiones)
  n_aceptada <- sum(decisiones$zona_decision == "decision_aceptada", na.rm = TRUE)
  n_frontera <- sum(decisiones$zona_decision == "frontera_revision", na.rm = TRUE)

  lineas <- c(
    "# Reporte tecnico DermAppVisual.DSNeuralRNAS",
    "",
    "## Alcance",
    "",
    "Este reporte corresponde a un flujo academico exploratorio de aprendizaje visual computacional. No emite diagnostico clinico.",
    "",
    "## Metricas globales",
    "",
    paste(capture.output(print(metricas$global)), collapse = "\n"),
    "",
    "## Metricas por clase",
    "",
    paste(capture.output(print(metricas$por_clase)), collapse = "\n"),
    "",
    "## Politica adaptativa y frontera",
    "",
    paste0("- Total evaluado: ", n_total),
    paste0("- Decision aceptada: ", n_aceptada),
    paste0("- Frontera de revision: ", n_frontera),
    ""
  )

  if (!is.null(coherencia)) {
    resumen <- as.data.frame(table(coherencia$coherencia_visual), stringsAsFactors = FALSE)
    names(resumen) <- c("coherencia_visual", "n")
    lineas <- c(lineas, "## Resumen de coherencia visual", "", paste(capture.output(print(resumen)), collapse = "\n"), "")
  }

  writeLines(lineas, con = archivo, useBytes = TRUE)
  archivo
}
