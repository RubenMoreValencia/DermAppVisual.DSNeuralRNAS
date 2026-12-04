#' Aplicar politica de coherencia visual critica DSNeuralRNAS
#'
#' Refina la politica controlada agregando una frontera para decisiones de
#' coherencia alta que siguen siendo sensibles por probabilidad moderada o
#' margen bajo. La finalidad es detectar errores visualmente coherentes: casos
#' donde las familias coinciden entre si, pero la separacion entre clases no es
#' suficientemente estable.
#'
#' @param predicciones Data frame producido por `predecir_coherencia_visual_ds()`.
#' @param umbral_prob Umbral minimo base de coherencia dominante.
#' @param umbral_margen Umbral minimo base de separacion.
#' @param umbral_acuerdo Umbral minimo base de acuerdo entre representaciones.
#' @param balance_minimo Minima diferencia de votos visuales para aceptar sin conflicto.
#' @param umbral_prob_estable Umbral de probabilidad para aceptar coherencia alta como estable.
#' @param umbral_margen_estable Umbral de margen para aceptar coherencia alta como estable.
#' @param usar_regla_o Si `TRUE`, basta con que probabilidad o margen sean sensibles
#'   para enviar a frontera. Si `FALSE`, exige ambas condiciones sensibles.
#' @return Data frame con decision, motivo y subtipo de coherencia.
#' @export
aplicar_politica_coherencia_visual_critica <- function(predicciones,
                                                       umbral_prob = 0.55,
                                                       umbral_margen = 0.10,
                                                       umbral_acuerdo = 0.60,
                                                       balance_minimo = 2,
                                                       umbral_prob_estable = 0.62,
                                                       umbral_margen_estable = 0.22,
                                                       usar_regla_o = TRUE) {
  salida <- aplicar_politica_coherencia_visual_controlada(
    predicciones,
    umbral_prob = umbral_prob,
    umbral_margen = umbral_margen,
    umbral_acuerdo = umbral_acuerdo,
    balance_minimo = balance_minimo
  )

  validar_columnas(
    salida,
    c("prob_max", "margen", "acuerdo_representaciones", "tipo_conflicto_visual", "zona_decision"),
    "predicciones"
  )

  coherencia_alta <- salida$tipo_conflicto_visual == "coherencia_alta"
  aceptada <- salida$zona_decision == "decision_aceptada"
  prob_sensible <- salida$prob_max < umbral_prob_estable
  margen_sensible <- salida$margen < umbral_margen_estable

  if (isTRUE(usar_regla_o)) {
    coherencia_alta_sensible <- coherencia_alta & aceptada & (prob_sensible | margen_sensible)
  } else {
    coherencia_alta_sensible <- coherencia_alta & aceptada & prob_sensible & margen_sensible
  }

  salida$subtipo_coherencia_visual <- ifelse(
    salida$tipo_conflicto_visual != "coherencia_alta",
    salida$tipo_conflicto_visual,
    ifelse(coherencia_alta_sensible, "coherencia_alta_sensible", "coherencia_alta_estable")
  )

  motivo_critico <- ifelse(
    prob_sensible & margen_sensible,
    "coherencia_alta_con_probabilidad_y_margen_sensibles",
    ifelse(prob_sensible,
           "coherencia_alta_con_probabilidad_moderada",
           "coherencia_alta_con_margen_sensible")
  )

  salida$zona_decision <- ifelse(coherencia_alta_sensible, "frontera_revision", salida$zona_decision)
  salida$motivo_decision <- ifelse(coherencia_alta_sensible, motivo_critico, salida$motivo_decision)
  salida$politica_visual <- "critica_por_coherencia_alta_sensible"
  salida$umbral_prob_estable <- umbral_prob_estable
  salida$umbral_margen_estable <- umbral_margen_estable
  salida$regla_critica <- ifelse(isTRUE(usar_regla_o), "probabilidad_o_margen", "probabilidad_y_margen")
  salida
}

#' Resumir errores aceptados y frontera de coherencia visual
#'
#' @param decisiones Data frame de decisiones con `clase_real`, `clase_predicha`
#'   y `zona_decision`.
#' @return Lista con resumen numerico y tablas principales.
#' @export
resumir_control_errores_coherencia <- function(decisiones) {
  validar_columnas(decisiones, c("clase_real", "clase_predicha", "zona_decision"), "decisiones")
  errores_aceptados <- decisiones[decisiones$clase_real != decisiones$clase_predicha & decisiones$zona_decision == "decision_aceptada", , drop = FALSE]
  errores_frontera <- decisiones[decisiones$clase_real != decisiones$clase_predicha & decisiones$zona_decision == "frontera_revision", , drop = FALSE]
  aceptadas <- decisiones[decisiones$zona_decision == "decision_aceptada", , drop = FALSE]
  frontera <- decisiones[decisiones$zona_decision == "frontera_revision", , drop = FALSE]
  list(
    n_total = nrow(decisiones),
    n_aceptadas = nrow(aceptadas),
    n_frontera = nrow(frontera),
    n_errores_aceptados = nrow(errores_aceptados),
    n_errores_frontera = nrow(errores_frontera),
    accuracy_aceptadas = if (nrow(aceptadas) > 0) mean(aceptadas$clase_real == aceptadas$clase_predicha, na.rm = TRUE) else NA_real_,
    accuracy_frontera = if (nrow(frontera) > 0) mean(frontera$clase_real == frontera$clase_predicha, na.rm = TRUE) else NA_real_,
    tabla_zonas = table(decisiones$zona_decision),
    tabla_conflicto_zona = if ("tipo_conflicto_visual" %in% names(decisiones)) table(decisiones$tipo_conflicto_visual, decisiones$zona_decision) else NULL,
    tabla_subtipo_zona = if ("subtipo_coherencia_visual" %in% names(decisiones)) table(decisiones$subtipo_coherencia_visual, decisiones$zona_decision) else NULL
  )
}
