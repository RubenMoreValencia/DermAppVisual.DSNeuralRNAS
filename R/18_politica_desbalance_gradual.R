
#' Unir data frames con columnas no identicas
#'
#' @param lista Lista de data frames.
#' @return Data frame unido, completando columnas faltantes con NA.
.rbind_relleno_ds <- function(lista) {
  lista <- lista[!vapply(lista, is.null, logical(1))]
  if (length(lista) == 0) {
    return(data.frame())
  }
  lista <- lapply(lista, as.data.frame, stringsAsFactors = FALSE)
  columnas <- unique(unlist(lapply(lista, names), use.names = FALSE))
  lista <- lapply(lista, function(x) {
    faltantes <- setdiff(columnas, names(x))
    if (length(faltantes) > 0) {
      for (nm in faltantes) x[[nm]] <- NA
    }
    x[, columnas, drop = FALSE]
  })
  out <- do.call(rbind, lista)
  rownames(out) <- NULL
  out
}

#' Calibrar control gradual de desbalance para malignant
#'
#' Evalua politicas DSNeuralRNAS de control de falsos positivos hacia
#' malignant, pero evita seleccionar una politica excesivamente restrictiva que
#' elimine casi todas las decisiones malignant aceptadas. La seleccion se hace
#' por perfiles: sensible, balanceado o estricto.
#'
#' @param decision_train_base Decision base de entrenamiento.
#' @param perfil Perfil de seleccion: `sensible`, `balanceado` o `estricto`.
#' @param grilla_prob_malignant Umbrales candidatos de probabilidad.
#' @param grilla_margen_malignant Umbrales candidatos de margen.
#' @param grilla_apoyo_fuerte Minimos candidatos de apoyo fuerte.
#' @param cobertura_min_aceptadas Cobertura minima aceptada.
#' @param precision_min_malignant Precision minima deseada para malignant aceptadas.
#' @param recall_min_malignant Recall minimo deseado para malignant aceptadas.
#' @param accuracy_min_aceptadas Accuracy minima deseada en decisiones aceptadas.
#' @return Lista con tabla de calibracion y politica seleccionada.
#' @export
calibrar_control_desbalance_malignant_gradual <- function(decision_train_base,
                                                          perfil = c("balanceado", "sensible", "estricto"),
                                                          grilla_prob_malignant = seq(0.56, 0.70, by = 0.02),
                                                          grilla_margen_malignant = seq(0.16, 0.32, by = 0.02),
                                                          grilla_apoyo_fuerte = c(1, 2, 3),
                                                          cobertura_min_aceptadas = NULL,
                                                          precision_min_malignant = NULL,
                                                          recall_min_malignant = NULL,
                                                          accuracy_min_aceptadas = NULL) {
  perfil <- match.arg(perfil)

  if (is.null(cobertura_min_aceptadas)) {
    cobertura_min_aceptadas <- switch(perfil,
      sensible = 0.65,
      balanceado = 0.58,
      estricto = 0.45
    )
  }
  if (is.null(precision_min_malignant)) {
    precision_min_malignant <- switch(perfil,
      sensible = 0.30,
      balanceado = 0.40,
      estricto = 0.60
    )
  }
  if (is.null(recall_min_malignant)) {
    recall_min_malignant <- switch(perfil,
      sensible = 0.45,
      balanceado = 0.25,
      estricto = 0.08
    )
  }
  if (is.null(accuracy_min_aceptadas)) {
    accuracy_min_aceptadas <- switch(perfil,
      sensible = 0.82,
      balanceado = 0.84,
      estricto = 0.88
    )
  }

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
          etiqueta_politica = paste0("calibracion_gradual_", perfil)
        )
        res <- resumir_politica_desbalance_malignant(
          dec,
          politica = paste0("prob_", prob, "_margen_", margen, "_apoyo_", apoyo)
        )
        res$umbral_prob_malignant <- prob
        res$umbral_margen_malignant <- margen
        res$min_apoyo_fuerte_malignant <- apoyo

        precision_mal <- ifelse(is.na(res$precision_malignant_aceptadas), 0, res$precision_malignant_aceptadas)
        recall_mal <- ifelse(is.na(res$recall_malignant_aceptadas), 0, res$recall_malignant_aceptadas)
        f1_mal_aceptadas <- ifelse(
          precision_mal + recall_mal == 0,
          0,
          2 * precision_mal * recall_mal / (precision_mal + recall_mal)
        )
        res$f1_malignant_aceptadas <- f1_mal_aceptadas

        peso_precision <- switch(perfil,
          sensible = 0.20,
          balanceado = 0.25,
          estricto = 0.35
        )
        peso_recall <- switch(perfil,
          sensible = 0.30,
          balanceado = 0.25,
          estricto = 0.10
        )
        peso_cobertura <- switch(perfil,
          sensible = 0.25,
          balanceado = 0.20,
          estricto = 0.10
        )
        peso_accuracy <- switch(perfil,
          sensible = 0.20,
          balanceado = 0.25,
          estricto = 0.35
        )

        res$score_gradual <-
          res$accuracy_aceptadas * peso_accuracy +
          precision_mal * peso_precision +
          recall_mal * peso_recall +
          res$cobertura_aceptadas * peso_cobertura +
          f1_mal_aceptadas * 0.05 -
          (res$n_fp_malignant_aceptados / max(1, res$n_total)) * 0.05

        registros[[k]] <- res
        k <- k + 1L
      }
    }
  }

  tabla <- .rbind_relleno_ds(registros)

  cumple <- tabla[
    !is.na(tabla$accuracy_aceptadas) &
      tabla$accuracy_aceptadas >= accuracy_min_aceptadas &
      tabla$cobertura_aceptadas >= cobertura_min_aceptadas &
      !is.na(tabla$precision_malignant_aceptadas) &
      tabla$precision_malignant_aceptadas >= precision_min_malignant &
      !is.na(tabla$recall_malignant_aceptadas) &
      tabla$recall_malignant_aceptadas >= recall_min_malignant,
    , drop = FALSE
  ]

  if (nrow(cumple) > 0) {
    orden <- order(-cumple$score_gradual, -cumple$f1_malignant_aceptadas, -cumple$cobertura_aceptadas)
    politica <- cumple[orden[1], , drop = FALSE]
    politica$seleccion_observacion <- paste0("cumple_restricciones_graduales_", perfil)
  } else {
    orden <- order(-tabla$score_gradual, -tabla$f1_malignant_aceptadas, -tabla$accuracy_aceptadas)
    politica <- tabla[orden[1], , drop = FALSE]
    politica$seleccion_observacion <- paste0("mejor_score_gradual_sin_cumplir_todo_", perfil)
  }

  politica$perfil_desbalance <- perfil
  list(calibracion = tabla, politica = politica)
}

#' Ejecutar control gradual de desbalance sobre base completa
#'
#' Genera tres politicas comparables: sensible, balanceada y estricta. Trabaja
#' sobre las decisiones ya calculadas en la ejecucion de base completa, sin
#' reprocesar imagenes.
#'
#' @param resultado_base_completa Objeto generado por base completa v0.2.1.
#' @param salida_dir Carpeta de salida.
#' @return Lista con politicas, decisiones test y comparativo.
#' @export
ejecutar_control_desbalance_gradual_base_completa <- function(resultado_base_completa,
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

  perfiles <- c("sensible", "balanceado", "estricto")
  calibraciones <- list()
  politicas <- list()
  decisiones_test <- list()
  resumenes <- list()

  decision_test_base <- resultado_base_completa$objeto_base_completa$decision_test_balanceada
  resumenes[[1]] <- resumir_politica_desbalance_malignant(decision_test_base, "balanceada_base_completa_v021")

  for (perfil in perfiles) {
    cal <- calibrar_control_desbalance_malignant_gradual(decision_train_base, perfil = perfil)
    pol <- cal$politica
    dec_test <- aplicar_control_desbalance_malignant(
      decision_test_base,
      umbral_prob_malignant = pol$umbral_prob_malignant,
      umbral_margen_malignant = pol$umbral_margen_malignant,
      min_apoyo_fuerte_malignant = pol$min_apoyo_fuerte_malignant,
      etiqueta_politica = paste0("desbalance_gradual_", perfil, "_v023")
    )
    res <- resumir_politica_desbalance_malignant(dec_test, paste0("desbalance_gradual_", perfil, "_v023"))
    res$perfil_desbalance <- perfil

    calibraciones[[perfil]] <- cal$calibracion
    politicas[[perfil]] <- pol
    decisiones_test[[perfil]] <- dec_test
    resumenes[[length(resumenes) + 1L]] <- res

    utils::write.csv(cal$calibracion, file.path(salida_dir, "frontera", paste0("calibracion_desbalance_gradual_", perfil, "_v023.csv")), row.names = FALSE)
    utils::write.csv(pol, file.path(salida_dir, "frontera", paste0("politica_desbalance_gradual_", perfil, "_v023.csv")), row.names = FALSE)
    utils::write.csv(dec_test, file.path(salida_dir, "frontera", paste0("decision_test_desbalance_gradual_", perfil, "_v023.csv")), row.names = FALSE)
  }

  comparativo <- .rbind_relleno_ds(resumenes)

  resultado <- list(
    version = "0.2.3.1",
    politica_base = politica_base,
    calibraciones = calibraciones,
    politicas = politicas,
    decision_test_base = decision_test_base,
    decisiones_test = decisiones_test,
    comparativo_gradual_test = comparativo,
    pesos_familias = resultado_base_completa$objeto_base_completa$pesos_familias,
    fecha = Sys.time()
  )

  saveRDS(resultado, file.path(salida_dir, "modelos", "resultado_control_desbalance_gradual_v023.rds"))
  utils::write.csv(comparativo, file.path(salida_dir, "control", "comparativo_desbalance_gradual_test_v023.csv"), row.names = FALSE)
  generar_reporte_desbalance_gradual_v023(resultado, file.path(salida_dir, "reportes", "reporte_control_desbalance_gradual_v023.md"))

  invisible(resultado)
}

#' Generar reporte de control gradual de desbalance v0.2.3
#'
#' @param resultado Resultado de `ejecutar_control_desbalance_gradual_base_completa()`.
#' @param archivo Ruta del reporte markdown.
#' @return Ruta del archivo generado.
#' @export
generar_reporte_desbalance_gradual_v023 <- function(resultado,
                                                    archivo = "outputs_base_completa/reportes/reporte_control_desbalance_gradual_v023.md") {
  dir.create(dirname(archivo), recursive = TRUE, showWarnings = FALSE)
  escribir <- function(x) utils::capture.output(print(x, row.names = FALSE))

  politicas_txt <- unlist(lapply(names(resultado$politicas), function(nm) {
    c("", paste0("### Perfil ", nm), "```", escribir(resultado$politicas[[nm]]), "```")
  }))

  lineas <- c(
    "# DermAppVisual.DSNeuralRNAS v0.2.3",
    "",
    "## Control gradual de desbalance malignant",
    "",
    "Esta version compara tres politicas internas DSNeuralRNAS: sensible, balanceada y estricta. La finalidad es reducir falsos positivos malignant aceptados sin eliminar por completo la sensibilidad hacia malignant.",
    "",
    "## Comparativo en test",
    "```",
    escribir(resultado$comparativo_gradual_test),
    "```",
    "",
    "## Politicas seleccionadas",
    politicas_txt,
    "",
    "## Lectura metodologica",
    "",
    "El perfil sensible prioriza recall malignant en aceptadas; el balanceado busca compromiso entre precision, recall y cobertura; el estricto prioriza precision y seguridad de la zona aceptada."
  )
  writeLines(unlist(lineas), archivo, useBytes = TRUE)
  archivo
}
