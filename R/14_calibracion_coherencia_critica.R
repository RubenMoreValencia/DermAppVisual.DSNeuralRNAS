#' Calibrar umbrales de coherencia visual critica
#'
#' Evalua una grilla de umbrales para la politica critica de coherencia visual.
#' La calibracion no cambia las representaciones ni incorpora tecnicas externas:
#' solo regula la aceptacion de decisiones en funcion de probabilidad, margen,
#' acuerdo y estabilidad visual. Su finalidad es encontrar un equilibrio entre
#' cobertura de decisiones aceptadas y reduccion de errores aceptados.
#'
#' @param predicciones Data frame producido por `predecir_coherencia_visual_ds()`.
#' @param grilla_prob_estable Vector numerico con umbrales candidatos de probabilidad estable.
#' @param grilla_margen_estable Vector numerico con umbrales candidatos de margen estable.
#' @param umbral_prob Umbral base de coherencia dominante.
#' @param umbral_margen Umbral base de separacion entre coherencias.
#' @param umbral_acuerdo Umbral base de acuerdo entre representaciones.
#' @param balance_minimo Diferencia minima de votos visuales para aceptar decisiones con margen sensible.
#' @param usar_regla_critica_o Si `TRUE`, probabilidad moderada o margen sensible envian a frontera.
#' @return Data frame con una fila por combinacion de umbrales y metricas de control.
#' @export
calibrar_umbral_coherencia_visual_critica <- function(predicciones,
                                                      grilla_prob_estable = seq(0.56, 0.68, by = 0.02),
                                                      grilla_margen_estable = seq(0.16, 0.30, by = 0.02),
                                                      umbral_prob = 0.55,
                                                      umbral_margen = 0.10,
                                                      umbral_acuerdo = 0.60,
                                                      balance_minimo = 2,
                                                      usar_regla_critica_o = TRUE) {
  validar_columnas(predicciones, c("clase_real", "clase_predicha", "prob_max", "margen"), "predicciones")

  grilla <- expand.grid(
    umbral_prob_estable = grilla_prob_estable,
    umbral_margen_estable = grilla_margen_estable,
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  )

  salida <- lapply(seq_len(nrow(grilla)), function(i) {
    p <- grilla$umbral_prob_estable[i]
    m <- grilla$umbral_margen_estable[i]

    decisiones <- aplicar_politica_coherencia_visual_critica(
      predicciones,
      umbral_prob = umbral_prob,
      umbral_margen = umbral_margen,
      umbral_acuerdo = umbral_acuerdo,
      balance_minimo = balance_minimo,
      umbral_prob_estable = p,
      umbral_margen_estable = m,
      usar_regla_o = usar_regla_critica_o
    )

    resumen <- resumir_control_errores_coherencia(decisiones)
    n_total <- resumen$n_total
    n_aceptadas <- resumen$n_aceptadas
    n_frontera <- resumen$n_frontera
    n_errores_aceptados <- resumen$n_errores_aceptados
    n_errores_frontera <- resumen$n_errores_frontera
    accuracy_aceptadas <- resumen$accuracy_aceptadas
    accuracy_frontera <- resumen$accuracy_frontera

    tabla_sub <- table(decisiones$subtipo_coherencia_visual, decisiones$zona_decision)
    obtener_tabla <- function(fila, col) {
      if (fila %in% rownames(tabla_sub) && col %in% colnames(tabla_sub)) {
        as.integer(tabla_sub[fila, col])
      } else {
        0L
      }
    }

    cobertura_aceptadas <- if (n_total > 0) n_aceptadas / n_total else NA_real_
    proporcion_frontera <- if (n_total > 0) n_frontera / n_total else NA_real_
    tasa_error_aceptadas <- if (n_aceptadas > 0) n_errores_aceptados / n_aceptadas else NA_real_
    tasa_error_frontera <- if (n_frontera > 0) n_errores_frontera / n_frontera else NA_real_

    # Puntaje prudente: prioriza exactitud en aceptadas, pero no ignora cobertura.
    score_prudente <- (accuracy_aceptadas * 0.70) + (cobertura_aceptadas * 0.30)
    if (!is.finite(score_prudente)) score_prudente <- NA_real_

    data.frame(
      umbral_prob_estable = p,
      umbral_margen_estable = m,
      n_total = n_total,
      n_aceptadas = n_aceptadas,
      n_frontera = n_frontera,
      cobertura_aceptadas = cobertura_aceptadas,
      proporcion_frontera = proporcion_frontera,
      n_errores_aceptados = n_errores_aceptados,
      n_errores_frontera = n_errores_frontera,
      tasa_error_aceptadas = tasa_error_aceptadas,
      tasa_error_frontera = tasa_error_frontera,
      accuracy_aceptadas = accuracy_aceptadas,
      accuracy_frontera = accuracy_frontera,
      aceptadas_estables = obtener_tabla("coherencia_alta_estable", "decision_aceptada"),
      frontera_estable = obtener_tabla("coherencia_alta_estable", "frontera_revision"),
      frontera_sensible = obtener_tabla("coherencia_alta_sensible", "frontera_revision"),
      frontera_media = obtener_tabla("coherencia_media", "frontera_revision"),
      frontera_conflicto = obtener_tabla("conflicto_visual_alto", "frontera_revision"),
      score_prudente = score_prudente,
      stringsAsFactors = FALSE
    )
  })

  salida <- do.call(rbind, salida)
  rownames(salida) <- NULL
  salida[order(-salida$score_prudente, salida$n_errores_aceptados, -salida$cobertura_aceptadas), , drop = FALSE]
}

#' Seleccionar politica calibrada de coherencia critica
#'
#' Selecciona una combinacion de umbrales desde una tabla de calibracion. La
#' seleccion favorece politicas prudentes: alta exactitud en la zona aceptada,
#' cobertura suficiente y frontera no excesiva.
#'
#' @param calibracion Data frame producido por `calibrar_umbral_coherencia_visual_critica()`.
#' @param accuracy_min_aceptadas Exactitud minima deseada en decisiones aceptadas.
#' @param cobertura_min_aceptadas Cobertura minima deseada de decisiones aceptadas.
#' @param frontera_max Proporcion maxima tolerable de frontera.
#' @param criterio Criterio de desempate: `prudente`, `cobertura` o `min_error`.
#' @return Una fila data.frame con la politica seleccionada.
#' @export
seleccionar_politica_coherencia_critica <- function(calibracion,
                                                    accuracy_min_aceptadas = 0.85,
                                                    cobertura_min_aceptadas = 0.30,
                                                    frontera_max = 0.70,
                                                    criterio = c("prudente", "cobertura", "min_error")) {
  criterio <- match.arg(criterio)
  validar_columnas(
    calibracion,
    c("umbral_prob_estable", "umbral_margen_estable", "accuracy_aceptadas", "cobertura_aceptadas", "proporcion_frontera", "n_errores_aceptados", "score_prudente"),
    "calibracion"
  )

  candidatas <- calibracion[
    calibracion$accuracy_aceptadas >= accuracy_min_aceptadas &
      calibracion$cobertura_aceptadas >= cobertura_min_aceptadas &
      calibracion$proporcion_frontera <= frontera_max,
    ,
    drop = FALSE
  ]

  if (nrow(candidatas) == 0) {
    candidatas <- calibracion
    candidatas$seleccion_observacion <- "sin_candidatas_estrictas_seleccion_por_mejor_score"
  } else {
    candidatas$seleccion_observacion <- "cumple_restricciones_prudentes"
  }

  if (criterio == "prudente") {
    orden <- order(-candidatas$score_prudente, candidatas$n_errores_aceptados, -candidatas$cobertura_aceptadas)
  } else if (criterio == "cobertura") {
    orden <- order(-candidatas$cobertura_aceptadas, -candidatas$accuracy_aceptadas, candidatas$n_errores_aceptados)
  } else {
    orden <- order(candidatas$n_errores_aceptados, -candidatas$accuracy_aceptadas, -candidatas$cobertura_aceptadas)
  }

  seleccion <- candidatas[orden[1], , drop = FALSE]
  rownames(seleccion) <- NULL
  seleccion
}

#' Aplicar politica critica calibrada
#'
#' Aplica la politica de coherencia critica usando una fila de calibracion
#' seleccionada. Es util para elegir umbrales con train y aplicarlos sobre test.
#'
#' @param predicciones Data frame producido por `predecir_coherencia_visual_ds()`.
#' @param politica_calibrada Fila producida por `seleccionar_politica_coherencia_critica()`.
#' @param umbral_prob Umbral base de coherencia dominante.
#' @param umbral_margen Umbral base de separacion entre coherencias.
#' @param umbral_acuerdo Umbral base de acuerdo entre representaciones.
#' @param balance_minimo Diferencia minima de votos visuales.
#' @param usar_regla_critica_o Si `TRUE`, probabilidad o margen sensible envian a frontera.
#' @return Data frame de decisiones calibradas.
#' @export
aplicar_politica_coherencia_visual_calibrada <- function(predicciones,
                                                         politica_calibrada,
                                                         umbral_prob = 0.55,
                                                         umbral_margen = 0.10,
                                                         umbral_acuerdo = 0.60,
                                                         balance_minimo = 2,
                                                         usar_regla_critica_o = TRUE) {
  validar_columnas(politica_calibrada, c("umbral_prob_estable", "umbral_margen_estable"), "politica_calibrada")
  decision <- aplicar_politica_coherencia_visual_critica(
    predicciones,
    umbral_prob = umbral_prob,
    umbral_margen = umbral_margen,
    umbral_acuerdo = umbral_acuerdo,
    balance_minimo = balance_minimo,
    umbral_prob_estable = as.numeric(politica_calibrada$umbral_prob_estable[1]),
    umbral_margen_estable = as.numeric(politica_calibrada$umbral_margen_estable[1]),
    usar_regla_o = usar_regla_critica_o
  )
  decision$politica_visual <- "critica_calibrada_por_grilla"
  decision
}
