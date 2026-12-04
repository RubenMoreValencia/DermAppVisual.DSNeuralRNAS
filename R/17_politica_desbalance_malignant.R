#' Agregar apoyos visuales fuertes por clase predicha
#'
#' Calcula cuantos votos provienen de las familias visuales consideradas mas
#' estables en el analisis de base completa: borde, forma y textura. Estos
#' apoyos se usan como evidencia DSNeuralRNAS interna para controlar decisiones
#' hacia la clase malignant en contextos desbalanceados.
#'
#' @param decision Data frame de decisiones producido por la matriz de
#'   coherencia visual.
#' @param familias_fuertes Familias visuales que se consideran evidencia fuerte.
#' @return El data frame original con columnas de apoyo visual fuerte.
#' @export
agregar_apoyo_visual_fuerte <- function(decision,
                                        familias_fuertes = c("borde", "forma", "textura")) {
  if (!is.data.frame(decision)) stop("decision debe ser un data frame.", call. = FALSE)

  out <- decision
  clases <- c("benign", "malignant")

  for (clase in clases) {
    conteo <- rep(0L, nrow(out))
    for (fam in familias_fuertes) {
      col <- paste0("clase_", fam)
      if (col %in% names(out)) {
        conteo <- conteo + as.integer(out[[col]] == clase)
      }
    }
    out[[paste0("apoyo_fuerte_", clase)]] <- conteo
  }

  out$apoyo_fuerte_predicho <- ifelse(
    out$clase_predicha == "malignant",
    out$apoyo_fuerte_malignant,
    out$apoyo_fuerte_benign
  )

  out
}

#' Aplicar control DSNeuralRNAS sensible a desbalance para malignant
#'
#' Revisa las decisiones aceptadas predichas como malignant y solo las mantiene
#' aceptadas cuando existe separacion suficiente y apoyo visual fuerte. Si la
#' evidencia no supera los umbrales, el caso pasa a frontera de revision. La
#' prediccion no se cambia; se cambia la politica de aceptacion.
#'
#' @param decision Data frame de decisiones.
#' @param umbral_prob_malignant Probabilidad minima para aceptar malignant.
#' @param umbral_margen_malignant Margen minimo para aceptar malignant.
#' @param min_apoyo_fuerte_malignant Minimo de votos entre borde, forma y
#'   textura para aceptar malignant.
#' @param familias_fuertes Familias consideradas evidencia fuerte.
#' @param etiqueta_politica Nombre de politica registrado en la salida.
#' @return Data frame con zona de decision ajustada y columnas de control.
#' @export
aplicar_control_desbalance_malignant <- function(decision,
                                                 umbral_prob_malignant = 0.64,
                                                 umbral_margen_malignant = 0.24,
                                                 min_apoyo_fuerte_malignant = 2,
                                                 familias_fuertes = c("borde", "forma", "textura"),
                                                 etiqueta_politica = "desbalance_malignant") {
  req <- c("clase_predicha", "prob_max", "margen", "zona_decision")
  faltantes <- setdiff(req, names(decision))
  if (length(faltantes) > 0) {
    stop("Faltan columnas requeridas: ", paste(faltantes, collapse = ", "), call. = FALSE)
  }

  out <- agregar_apoyo_visual_fuerte(decision, familias_fuertes = familias_fuertes)

  if (!"subtipo_coherencia_visual" %in% names(out)) {
    if ("tipo_conflicto_visual" %in% names(out)) {
      out$subtipo_coherencia_visual <- as.character(out$tipo_conflicto_visual)
    } else {
      out$subtipo_coherencia_visual <- rep("no_disponible", nrow(out))
    }
  }

  if (!"motivo_decision" %in% names(out)) {
    out$motivo_decision <- rep(NA_character_, nrow(out))
  }

  regla_malignant_debil <-
    out$clase_predicha == "malignant" &
    out$zona_decision == "decision_aceptada" &
    (
      is.na(out$prob_max) |
        is.na(out$margen) |
        out$prob_max < umbral_prob_malignant |
        out$margen < umbral_margen_malignant |
        out$apoyo_fuerte_malignant < min_apoyo_fuerte_malignant
    )

  out$zona_decision_original <- out$zona_decision
  out$motivo_decision_original <- out$motivo_decision
  out$control_desbalance_malignant <- ifelse(
    regla_malignant_debil,
    "malignant_a_frontera_por_evidencia_insuficiente",
    "sin_cambio"
  )

  out$zona_decision[regla_malignant_debil] <- "frontera_revision"
  out$motivo_decision[regla_malignant_debil] <- "frontera_por_control_desbalance_malignant"
  out$subtipo_coherencia_visual[regla_malignant_debil] <- "malignant_sensible_desbalance"

  out$umbral_prob_malignant <- umbral_prob_malignant
  out$umbral_margen_malignant <- umbral_margen_malignant
  out$min_apoyo_fuerte_malignant <- min_apoyo_fuerte_malignant
  out$politica_desbalance <- etiqueta_politica

  out
}

#' Resumir decisiones con control de desbalance
#'
#' Calcula indicadores generales y especificos para falsos positivos hacia
#' malignant, utiles para comparar politicas DSNeuralRNAS en base desbalanceada.
#'
#' @param decision Data frame con clase real, clase predicha y zona de decision.
#' @param politica Nombre de la politica evaluada.
#' @return Data frame resumen.
#' @export
resumir_politica_desbalance_malignant <- function(decision,
                                                  politica = "desbalance_malignant") {
  req <- c("clase_real", "clase_predicha", "zona_decision")
  faltantes <- setdiff(req, names(decision))
  if (length(faltantes) > 0) {
    stop("Faltan columnas requeridas: ", paste(faltantes, collapse = ", "), call. = FALSE)
  }

  aceptadas <- decision[decision$zona_decision == "decision_aceptada", , drop = FALSE]
  frontera <- decision[decision$zona_decision == "frontera_revision", , drop = FALSE]

  pred_mal_aceptadas <- aceptadas[aceptadas$clase_predicha == "malignant", , drop = FALSE]
  real_mal_aceptadas <- aceptadas[aceptadas$clase_real == "malignant", , drop = FALSE]

  precision_malignant_aceptadas <- if (nrow(pred_mal_aceptadas) == 0) {
    NA_real_
  } else {
    mean(pred_mal_aceptadas$clase_real == "malignant", na.rm = TRUE)
  }

  recall_malignant_aceptadas <- if (nrow(real_mal_aceptadas) == 0) {
    NA_real_
  } else {
    mean(real_mal_aceptadas$clase_predicha == "malignant", na.rm = TRUE)
  }

  data.frame(
    politica = politica,
    n_total = nrow(decision),
    n_aceptadas = nrow(aceptadas),
    n_frontera = nrow(frontera),
    cobertura_aceptadas = if (nrow(decision) == 0) NA_real_ else nrow(aceptadas) / nrow(decision),
    proporcion_frontera = if (nrow(decision) == 0) NA_real_ else nrow(frontera) / nrow(decision),
    n_errores_aceptados = if (nrow(aceptadas) == 0) 0L else sum(aceptadas$clase_real != aceptadas$clase_predicha, na.rm = TRUE),
    accuracy_aceptadas = if (nrow(aceptadas) == 0) NA_real_ else mean(aceptadas$clase_real == aceptadas$clase_predicha, na.rm = TRUE),
    n_fp_malignant_total = sum(decision$clase_real == "benign" & decision$clase_predicha == "malignant", na.rm = TRUE),
    n_fp_malignant_aceptados = sum(aceptadas$clase_real == "benign" & aceptadas$clase_predicha == "malignant", na.rm = TRUE),
    n_pred_malignant_aceptadas = nrow(pred_mal_aceptadas),
    precision_malignant_aceptadas = precision_malignant_aceptadas,
    recall_malignant_aceptadas = recall_malignant_aceptadas,
    stringsAsFactors = FALSE
  )
}

#' Calibrar control de desbalance para malignant
#'
#' Evalua una grilla de umbrales sobre una decision base de entrenamiento y
#' selecciona politicas candidatas que reducen falsos positivos malignant en la
#' zona aceptada sin destruir la cobertura aceptada.
#'
#' @param decision_train_base Decision base de entrenamiento ya calibrada o
#'   balanceada.
#' @param grilla_prob_malignant Umbrales candidatos de probabilidad malignant.
#' @param grilla_margen_malignant Umbrales candidatos de margen malignant.
#' @param grilla_apoyo_fuerte Minimos candidatos de apoyo fuerte.
#' @param cobertura_min_aceptadas Cobertura minima deseada.
#' @param accuracy_min_aceptadas Accuracy minima deseada en aceptadas.
#' @param precision_min_malignant_aceptadas Precision minima deseada para
#'   predicciones malignant aceptadas.
#' @return Lista con tabla de calibracion y politica seleccionada.
#' @export
calibrar_control_desbalance_malignant <- function(decision_train_base,
                                                  grilla_prob_malignant = seq(0.60, 0.70, by = 0.02),
                                                  grilla_margen_malignant = seq(0.18, 0.32, by = 0.02),
                                                  grilla_apoyo_fuerte = c(2, 3),
                                                  cobertura_min_aceptadas = 0.55,
                                                  accuracy_min_aceptadas = 0.82,
                                                  precision_min_malignant_aceptadas = 0.30) {
  registros <- list()
  k <- 1L

  for (prob in grilla_prob_malignant) {
    for (margen in grilla_margen_malignant) {
      for (apoyo in grilla_apoyo_fuerte) {
        dec <- aplicar_control_desbalance_malignant(
          decision_train_base,
          umbral_prob_malignant = prob,
          umbral_margen_malignant = margen,
          min_apoyo_fuerte_malignant = apoyo,
          etiqueta_politica = "calibracion_desbalance_train"
        )
        res <- resumir_politica_desbalance_malignant(
          dec,
          politica = paste0("prob_", prob, "_margen_", margen, "_apoyo_", apoyo)
        )
        res$umbral_prob_malignant <- prob
        res$umbral_margen_malignant <- margen
        res$min_apoyo_fuerte_malignant <- apoyo
        res$score_desbalance <-
          res$accuracy_aceptadas * 0.35 +
          ifelse(is.na(res$precision_malignant_aceptadas), 0, res$precision_malignant_aceptadas) * 0.30 +
          res$cobertura_aceptadas * 0.20 +
          (1 - res$proporcion_frontera) * 0.10 -
          (res$n_fp_malignant_aceptados / max(1, res$n_total)) * 0.05
        registros[[k]] <- res
        k <- k + 1L
      }
    }
  }

  tabla <- do.call(rbind, registros)
  rownames(tabla) <- NULL

  cumple <- tabla[
    !is.na(tabla$accuracy_aceptadas) &
      tabla$accuracy_aceptadas >= accuracy_min_aceptadas &
      tabla$cobertura_aceptadas >= cobertura_min_aceptadas &
      (is.na(tabla$precision_malignant_aceptadas) | tabla$precision_malignant_aceptadas >= precision_min_malignant_aceptadas),
    , drop = FALSE
  ]

  if (nrow(cumple) > 0) {
    orden <- order(-cumple$score_desbalance, -cumple$cobertura_aceptadas, cumple$n_fp_malignant_aceptados)
    politica <- cumple[orden[1], , drop = FALSE]
    politica$seleccion_observacion <- "cumple_restricciones_desbalance"
  } else {
    orden <- order(-tabla$score_desbalance, -tabla$accuracy_aceptadas, tabla$n_fp_malignant_aceptados)
    politica <- tabla[orden[1], , drop = FALSE]
    politica$seleccion_observacion <- "mejor_score_sin_cumplir_todas_las_restricciones"
  }

  list(calibracion = tabla, politica = politica)
}

#' Ejecutar control de desbalance sobre resultado de base completa
#'
#' Usa el objeto de la ejecucion v0.2.1 para calibrar y aplicar una politica
#' sensible a desbalance. No reprocesa imagenes; trabaja sobre las decisiones y
#' predicciones ya calculadas.
#'
#' @param resultado_base_completa Objeto generado por
#'   `ejecutar_analisis_base_completa_png128()`.
#' @param salida_dir Carpeta de salidas.
#' @return Lista con calibracion, politica, decisiones y comparativo.
#' @export
ejecutar_control_desbalance_base_completa <- function(resultado_base_completa,
                                                     salida_dir = "outputs_base_completa") {
  if (is.null(resultado_base_completa$objeto_base_completa)) {
    stop("resultado_base_completa no contiene objeto_base_completa.", call. = FALSE)
  }
  if (is.null(resultado_base_completa$resultado_coherencia$pred_train)) {
    stop("No se encontro pred_train en resultado_base_completa$resultado_coherencia.", call. = FALSE)
  }

  dir.create(file.path(salida_dir, "frontera"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(salida_dir, "control"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(salida_dir, "modelos"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(salida_dir, "reportes"), recursive = TRUE, showWarnings = FALSE)

  politica_base <- resultado_base_completa$objeto_base_completa$politica_balanceada

  decision_train_base <- aplicar_politica_coherencia_visual_calibrada(
    resultado_base_completa$resultado_coherencia$pred_train,
    politica_base,
    umbral_prob = 0.55,
    umbral_margen = 0.10,
    umbral_acuerdo = 0.60,
    balance_minimo = 2,
    usar_regla_critica_o = TRUE
  )

  calibracion <- calibrar_control_desbalance_malignant(decision_train_base)
  politica <- calibracion$politica

  decision_test_base <- resultado_base_completa$objeto_base_completa$decision_test_balanceada
  decision_test_desbalance <- aplicar_control_desbalance_malignant(
    decision_test_base,
    umbral_prob_malignant = politica$umbral_prob_malignant,
    umbral_margen_malignant = politica$umbral_margen_malignant,
    min_apoyo_fuerte_malignant = politica$min_apoyo_fuerte_malignant,
    etiqueta_politica = "desbalance_malignant_base_completa_v022"
  )

  comparativo <- rbind(
    resumir_politica_desbalance_malignant(decision_test_base, "balanceada_base_completa_v021"),
    resumir_politica_desbalance_malignant(decision_test_desbalance, "desbalance_malignant_v022")
  )
  rownames(comparativo) <- NULL

  resultado <- list(
    version = "0.2.2",
    politica_base = politica_base,
    calibracion_train_desbalance = calibracion$calibracion,
    politica_desbalance = politica,
    decision_test_base = decision_test_base,
    decision_test_desbalance = decision_test_desbalance,
    comparativo_desbalance_test = comparativo,
    pesos_familias = resultado_base_completa$objeto_base_completa$pesos_familias,
    fecha = Sys.time()
  )

  saveRDS(resultado, file.path(salida_dir, "modelos", "resultado_control_desbalance_malignant_v022.rds"))
  utils::write.csv(calibracion$calibracion, file.path(salida_dir, "frontera", "calibracion_desbalance_malignant_train_v022.csv"), row.names = FALSE)
  utils::write.csv(politica, file.path(salida_dir, "frontera", "politica_desbalance_malignant_v022.csv"), row.names = FALSE)
  utils::write.csv(decision_test_desbalance, file.path(salida_dir, "frontera", "decision_test_desbalance_malignant_v022.csv"), row.names = FALSE)
  utils::write.csv(comparativo, file.path(salida_dir, "control", "comparativo_desbalance_malignant_test_v022.csv"), row.names = FALSE)

  generar_reporte_desbalance_malignant_v022(resultado, file.path(salida_dir, "reportes", "reporte_control_desbalance_malignant_v022.md"))

  invisible(resultado)
}

#' Generar reporte de control de desbalance malignant v0.2.2
#'
#' @param resultado Resultado de `ejecutar_control_desbalance_base_completa()`.
#' @param archivo Ruta del reporte markdown.
#' @return Ruta del archivo generado.
#' @export
generar_reporte_desbalance_malignant_v022 <- function(resultado,
                                                      archivo = "outputs_base_completa/reportes/reporte_control_desbalance_malignant_v022.md") {
  dir.create(dirname(archivo), recursive = TRUE, showWarnings = FALSE)
  escribir <- function(x) utils::capture.output(print(x, row.names = FALSE))

  lineas <- c(
    "# DermAppVisual.DSNeuralRNAS v0.2.2",
    "",
    "## Control DSNeuralRNAS sensible a desbalance",
    "",
    "Esta version no cambia el clasificador visual ni incorpora tecnicas externas. Ajusta la politica de aceptacion para decisiones predichas como malignant en la base completa PNG 128x128.",
    "",
    "## Politica seleccionada",
    "```",
    escribir(resultado$politica_desbalance),
    "```",
    "",
    "## Comparativo en test",
    "```",
    escribir(resultado$comparativo_desbalance_test),
    "```",
    "",
    "## Lectura metodologica",
    "",
    "El control de desbalance exige que las decisiones aceptadas hacia malignant tengan probabilidad, margen y apoyo suficiente de familias visuales fuertes. Si la evidencia no es suficiente, la prediccion se conserva, pero el caso se deriva a frontera de revision."
  )
  writeLines(unlist(lineas), archivo, useBytes = TRUE)
  archivo
}
