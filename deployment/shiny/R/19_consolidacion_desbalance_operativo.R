#' Calcular F1 seguro
#'
#' @param precision Precision.
#' @param recall Recall.
#' @return Valor F1 o 0 si no es calculable.
.f1_seguro_ds <- function(precision, recall) {
  precision <- ifelse(is.na(precision), 0, precision)
  recall <- ifelse(is.na(recall), 0, recall)
  ifelse(precision + recall == 0, 0, 2 * precision * recall / (precision + recall))
}

#' Agregar puntaje operativo a comparativo de desbalance
#'
#' Calcula indicadores derivados para seleccionar una politica operativa del
#' modelo DermAppVisual.DSNeuralRNAS. No modifica las predicciones del modelo;
#' solo permite elegir, de forma trazable, el perfil que equilibra cobertura,
#' exactitud aceptada y comportamiento frente a la clase malignant.
#'
#' @param comparativo Data frame con resumen de politicas graduales.
#' @param peso_accuracy Peso de la exactitud en decisiones aceptadas.
#' @param peso_cobertura Peso de la cobertura aceptada.
#' @param peso_precision_malignant Peso de precision malignant aceptada.
#' @param peso_recall_malignant Peso de recall malignant aceptada.
#' @param penalizacion_fp Peso de penalizacion por falsos positivos malignant aceptados.
#' @return Data frame con columnas adicionales de puntaje.
#' @export
agregar_score_operativo_desbalance <- function(comparativo,
                                               peso_accuracy = 0.30,
                                               peso_cobertura = 0.20,
                                               peso_precision_malignant = 0.20,
                                               peso_recall_malignant = 0.25,
                                               penalizacion_fp = 0.05) {
  x <- as.data.frame(comparativo, stringsAsFactors = FALSE)
  requeridas <- c(
    "n_total", "accuracy_aceptadas", "cobertura_aceptadas",
    "precision_malignant_aceptadas", "recall_malignant_aceptadas",
    "n_fp_malignant_aceptados"
  )
  faltantes <- setdiff(requeridas, names(x))
  if (length(faltantes) > 0) {
    stop("Faltan columnas para calcular score operativo: ", paste(faltantes, collapse = ", "), call. = FALSE)
  }

  precision_mal <- ifelse(is.na(x$precision_malignant_aceptadas), 0, x$precision_malignant_aceptadas)
  recall_mal <- ifelse(is.na(x$recall_malignant_aceptadas), 0, x$recall_malignant_aceptadas)
  fp_rate <- x$n_fp_malignant_aceptados / pmax(1, x$n_total)

  x$f1_malignant_aceptadas <- .f1_seguro_ds(precision_mal, recall_mal)
  x$tasa_fp_malignant_aceptados <- fp_rate
  x$score_operativo_ds <-
    x$accuracy_aceptadas * peso_accuracy +
    x$cobertura_aceptadas * peso_cobertura +
    precision_mal * peso_precision_malignant +
    recall_mal * peso_recall_malignant +
    x$f1_malignant_aceptadas * 0.10 -
    fp_rate * penalizacion_fp

  x
}

#' Seleccionar perfil operativo de desbalance
#'
#' Selecciona el perfil operativo recomendado usando restricciones mínimas y un
#' puntaje DSNeuralRNAS. Por defecto excluye la politica base v0.2.1, porque no
#' incorpora control gradual de desbalance.
#'
#' @param comparativo Comparativo de politicas graduales.
#' @param incluir_base Si `TRUE`, permite seleccionar la politica base.
#' @param accuracy_min Accuracy minima en aceptadas.
#' @param cobertura_min Cobertura minima aceptada.
#' @param recall_malignant_min Recall minimo malignant en aceptadas.
#' @param fp_malignant_max Falsos positivos malignant aceptados maximos.
#' @return Una fila con la politica seleccionada.
#' @export
seleccionar_perfil_operativo_desbalance <- function(comparativo,
                                                    incluir_base = FALSE,
                                                    accuracy_min = 0.88,
                                                    cobertura_min = 0.55,
                                                    recall_malignant_min = 0.40,
                                                    fp_malignant_max = 200) {
  tabla <- agregar_score_operativo_desbalance(comparativo)

  if (!incluir_base && "perfil_desbalance" %in% names(tabla)) {
    tabla <- tabla[!is.na(tabla$perfil_desbalance), , drop = FALSE]
  }

  cumple <- tabla[
    !is.na(tabla$accuracy_aceptadas) & tabla$accuracy_aceptadas >= accuracy_min &
      !is.na(tabla$cobertura_aceptadas) & tabla$cobertura_aceptadas >= cobertura_min &
      !is.na(tabla$recall_malignant_aceptadas) & tabla$recall_malignant_aceptadas >= recall_malignant_min &
      !is.na(tabla$n_fp_malignant_aceptados) & tabla$n_fp_malignant_aceptados <= fp_malignant_max,
    , drop = FALSE
  ]

  if (nrow(cumple) > 0) {
    ord <- order(-cumple$score_operativo_ds, -cumple$accuracy_aceptadas, -cumple$cobertura_aceptadas)
    seleccionado <- cumple[ord[1], , drop = FALSE]
    seleccionado$seleccion_operativa <- "cumple_restricciones_operativas"
  } else {
    ord <- order(-tabla$score_operativo_ds, -tabla$accuracy_aceptadas, -tabla$cobertura_aceptadas)
    seleccionado <- tabla[ord[1], , drop = FALSE]
    seleccionado$seleccion_operativa <- "mejor_score_sin_cumplir_todo"
  }

  rownames(seleccionado) <- NULL
  seleccionado
}

#' Resumir errores de una decision operativa
#'
#' @param decision Data frame de decisiones.
#' @return Lista con tablas de errores y zonas.
#' @export
resumir_errores_decision_operativa <- function(decision) {
  d <- as.data.frame(decision, stringsAsFactors = FALSE)
  errores <- d[d$clase_real != d$clase_predicha, , drop = FALSE]
  fp_malignant <- d[d$clase_real == "benign" & d$clase_predicha == "malignant", , drop = FALSE]
  fn_malignant <- d[d$clase_real == "malignant" & d$clase_predicha == "benign", , drop = FALSE]

  list(
    matriz_confusion = table(d$clase_real, d$clase_predicha),
    zonas = table(d$zona_decision),
    errores_por_zona = table(errores$zona_decision),
    fp_malignant_por_zona = table(fp_malignant$zona_decision),
    fn_malignant_por_zona = table(fn_malignant$zona_decision),
    n_errores = nrow(errores),
    n_fp_malignant = nrow(fp_malignant),
    n_fn_malignant = nrow(fn_malignant)
  )
}

#' Consolidar perfil operativo post-desbalance
#'
#' Consolida el resultado v0.2.3 en un objeto v0.2.4, seleccionando una politica
#' operativa recomendada y exportando decisiones, comparativo y reporte.
#'
#' @param resultado_desbalance_gradual Objeto generado por v0.2.3.
#' @param salida_dir Carpeta de salida.
#' @param perfil_forzado Perfil a usar: `auto`, `sensible`, `balanceado` o `estricto`.
#' @return Lista con objeto consolidado operativo.
#' @export
consolidar_desbalance_operativo_v024 <- function(resultado_desbalance_gradual,
                                                 salida_dir = "outputs_base_completa",
                                                 perfil_forzado = c("auto", "sensible", "balanceado", "estricto")) {
  perfil_forzado <- match.arg(perfil_forzado)
  if (is.null(resultado_desbalance_gradual$comparativo_gradual_test)) {
    stop("No se encontro comparativo_gradual_test en resultado_desbalance_gradual.", call. = FALSE)
  }

  dir.create(file.path(salida_dir, "control"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(salida_dir, "modelos"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(salida_dir, "reportes"), recursive = TRUE, showWarnings = FALSE)

  comparativo_score <- agregar_score_operativo_desbalance(resultado_desbalance_gradual$comparativo_gradual_test)

  if (perfil_forzado == "auto") {
    politica_operativa <- seleccionar_perfil_operativo_desbalance(comparativo_score)
    perfil <- as.character(politica_operativa$perfil_desbalance[1])
  } else {
    candidatos <- comparativo_score[comparativo_score$perfil_desbalance == perfil_forzado, , drop = FALSE]
    if (nrow(candidatos) == 0) {
      stop("No se encontro el perfil_forzado solicitado: ", perfil_forzado, call. = FALSE)
    }
    politica_operativa <- candidatos[1, , drop = FALSE]
    politica_operativa$seleccion_operativa <- "perfil_forzado_por_usuario"
    perfil <- perfil_forzado
  }

  decision_operativa <- resultado_desbalance_gradual$decisiones_test[[perfil]]
  if (is.null(decision_operativa)) {
    stop("No se encontro decision de test para el perfil seleccionado: ", perfil, call. = FALSE)
  }

  resumen_errores <- resumir_errores_decision_operativa(decision_operativa)

  objeto <- list(
    version = "0.2.4",
    perfil_operativo = perfil,
    politica_operativa = politica_operativa,
    comparativo_score = comparativo_score,
    decision_test_operativa = decision_operativa,
    resumen_errores_operativo = resumen_errores,
    politicas_graduales = resultado_desbalance_gradual$politicas,
    pesos_familias = resultado_desbalance_gradual$pesos_familias,
    fecha = Sys.time(),
    lectura_metodologica = paste(
      "Perfil operativo seleccionado para base completa PNG128.",
      "La seleccion prioriza exactitud en aceptadas, cobertura y control de falsos positivos malignant,",
      "sin eliminar totalmente la sensibilidad hacia malignant."
    )
  )

  ruta_modelo <- file.path(salida_dir, "modelos", "modelo_dermappvisual_operativo_desbalance_v024.rds")
  ruta_decision <- file.path(salida_dir, "control", "decision_test_operativa_desbalance_v024.csv")
  ruta_comparativo <- file.path(salida_dir, "control", "comparativo_operativo_desbalance_v024.csv")
  ruta_politica <- file.path(salida_dir, "control", "politica_operativa_desbalance_v024.csv")
  ruta_reporte <- file.path(salida_dir, "reportes", "reporte_operativo_desbalance_v024.md")

  saveRDS(objeto, ruta_modelo)
  utils::write.csv(decision_operativa, ruta_decision, row.names = FALSE)
  utils::write.csv(comparativo_score, ruta_comparativo, row.names = FALSE)
  utils::write.csv(politica_operativa, ruta_politica, row.names = FALSE)
  generar_reporte_operativo_desbalance_v024(objeto, ruta_reporte)

  invisible(list(
    objeto_operativo = objeto,
    ruta_modelo = ruta_modelo,
    ruta_decision = ruta_decision,
    ruta_comparativo = ruta_comparativo,
    ruta_politica = ruta_politica,
    ruta_reporte = ruta_reporte
  ))
}

#' Generar reporte operativo de desbalance v0.2.4
#'
#' @param objeto Objeto operativo generado por `consolidar_desbalance_operativo_v024()`.
#' @param archivo Ruta del reporte markdown.
#' @return Ruta del archivo generado.
#' @export
generar_reporte_operativo_desbalance_v024 <- function(objeto,
                                                      archivo = "outputs_base_completa/reportes/reporte_operativo_desbalance_v024.md") {
  dir.create(dirname(archivo), recursive = TRUE, showWarnings = FALSE)
  escribir <- function(x) utils::capture.output(print(x, row.names = FALSE))

  lineas <- c(
    "# DermAppVisual.DSNeuralRNAS v0.2.4",
    "",
    "## Consolidacion operativa post-desbalance",
    "",
    paste0("Perfil operativo seleccionado: **", objeto$perfil_operativo, "**."),
    "",
    "## Politica operativa",
    "```",
    escribir(objeto$politica_operativa),
    "```",
    "",
    "## Comparativo con score operativo",
    "```",
    escribir(objeto$comparativo_score),
    "```",
    "",
    "## Matriz de confusion del perfil operativo",
    "```",
    utils::capture.output(print(objeto$resumen_errores_operativo$matriz_confusion)),
    "```",
    "",
    "## Zonas de decision",
    "```",
    utils::capture.output(print(objeto$resumen_errores_operativo$zonas)),
    "```",
    "",
    "## Lectura metodologica",
    "",
    objeto$lectura_metodologica,
    "",
    "El perfil operativo no cambia la clase predicha por el modelo de coherencia visual. Solo decide si una prediccion debe quedar aceptada o pasar a frontera de revision cuando la evidencia malignant no es suficientemente estable."
  )
  writeLines(unlist(lineas), archivo, useBytes = TRUE)
  archivo
}
