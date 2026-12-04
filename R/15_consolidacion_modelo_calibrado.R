#' Resumir decisiones por zona de coherencia visual
#'
#' Calcula indicadores de control para una tabla de decisiones generada por
#' DermAppVisual.DSNeuralRNAS. Esta funcion es usada para comparar politicas
#' de decision aceptada y frontera de revision sin modificar el modelo visual.
#'
#' @param decisiones Data frame con columnas `clase_real`, `clase_predicha` y
#'   `zona_decision`.
#' @param nombre_politica Nombre descriptivo de la politica evaluada.
#' @return Data frame con indicadores de cobertura, errores y exactitud por zona.
#' @export
resumir_politica_coherencia_visual <- function(decisiones,
                                               nombre_politica = "politica") {
  validar_columnas(decisiones, c("clase_real", "clase_predicha", "zona_decision"), "decisiones")

  n_total <- nrow(decisiones)
  aceptadas <- decisiones[decisiones$zona_decision == "decision_aceptada", , drop = FALSE]
  frontera <- decisiones[decisiones$zona_decision == "frontera_revision", , drop = FALSE]

  n_aceptadas <- nrow(aceptadas)
  n_frontera <- nrow(frontera)
  n_errores_aceptados <- if (n_aceptadas > 0) sum(aceptadas$clase_real != aceptadas$clase_predicha, na.rm = TRUE) else 0L
  n_errores_frontera <- if (n_frontera > 0) sum(frontera$clase_real != frontera$clase_predicha, na.rm = TRUE) else 0L

  accuracy_aceptadas <- if (n_aceptadas > 0) mean(aceptadas$clase_real == aceptadas$clase_predicha, na.rm = TRUE) else NA_real_
  accuracy_frontera <- if (n_frontera > 0) mean(frontera$clase_real == frontera$clase_predicha, na.rm = TRUE) else NA_real_

  data.frame(
    politica = nombre_politica,
    n_total = n_total,
    n_aceptadas = n_aceptadas,
    n_frontera = n_frontera,
    cobertura_aceptadas = if (n_total > 0) n_aceptadas / n_total else NA_real_,
    proporcion_frontera = if (n_total > 0) n_frontera / n_total else NA_real_,
    n_errores_aceptados = n_errores_aceptados,
    n_errores_frontera = n_errores_frontera,
    accuracy_aceptadas = accuracy_aceptadas,
    accuracy_frontera = accuracy_frontera,
    stringsAsFactors = FALSE
  )
}

#' Comparar politicas de coherencia visual
#'
#' Compara la politica controlada original y la politica critica calibrada.
#' Esta comparacion permite documentar el cambio metodologico principal de la
#' version 0.2.0: reducir errores aceptados aunque aumente la frontera.
#'
#' @param decision_controlada Data frame de decisiones antes de calibrar.
#' @param decision_calibrada Data frame de decisiones con politica critica calibrada.
#' @return Data frame comparativo.
#' @export
comparar_politicas_coherencia_visual <- function(decision_controlada,
                                                 decision_calibrada) {
  base <- resumir_politica_coherencia_visual(decision_controlada, "controlada")
  calibrada <- resumir_politica_coherencia_visual(decision_calibrada, "critica_calibrada")
  comparativo <- rbind(base, calibrada)
  rownames(comparativo) <- NULL
  comparativo
}

#' Seleccionar politica balanceada desde calibracion
#'
#' Selecciona una politica alternativa orientada a mayor cobertura, manteniendo
#' una exactitud minima en decisiones aceptadas. Es util para dejar dos modos
#' operativos documentados: prudente y balanceado.
#'
#' @param calibracion Data frame de calibracion de umbrales.
#' @param accuracy_min_aceptadas Exactitud minima aceptable en decisiones aceptadas.
#' @param cobertura_min_aceptadas Cobertura minima deseada.
#' @param frontera_max Proporcion maxima de frontera permitida.
#' @return Una fila data frame con la politica balanceada seleccionada.
#' @export
seleccionar_politica_balanceada_coherencia <- function(calibracion,
                                                       accuracy_min_aceptadas = 0.84,
                                                       cobertura_min_aceptadas = 0.50,
                                                       frontera_max = 0.60) {
  validar_columnas(
    calibracion,
    c("umbral_prob_estable", "umbral_margen_estable", "accuracy_aceptadas", "cobertura_aceptadas", "proporcion_frontera", "n_errores_aceptados"),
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
    candidatas$seleccion_observacion <- "sin_candidatas_balanceadas_seleccion_por_cobertura"
  } else {
    candidatas$seleccion_observacion <- "cumple_restricciones_balanceadas"
  }

  orden <- order(-candidatas$cobertura_aceptadas, -candidatas$accuracy_aceptadas, candidatas$n_errores_aceptados)
  seleccion <- candidatas[orden[1], , drop = FALSE]
  rownames(seleccion) <- NULL
  seleccion
}

#' Consolidar modelo calibrado de coherencia visual
#'
#' Crea un objeto final de consolidacion para DermAppVisual.DSNeuralRNAS. El
#' objeto conserva el modelo de coherencia visual, los pesos por familia, la
#' politica prudente calibrada, una politica balanceada alternativa, metricas,
#' comparacion de politicas y tablas de decision/frontera. No incorpora tecnicas
#' externas: consolida la matriz de coherencia visual DSNeuralRNAS.
#'
#' @param resultado_calibracion Lista producida por `scripts/11_calibrar_coherencia_visual_png128.R`.
#' @param salida_dir Carpeta base de salidas.
#' @param nombre_modelo Nombre del archivo RDS consolidado.
#' @return Lista con objeto consolidado y rutas generadas.
#' @export
consolidar_modelo_coherencia_visual <- function(resultado_calibracion,
                                                salida_dir = "outputs",
                                                nombre_modelo = "modelo_dermappvisual_coherencia_calibrada_v020.rds") {
  if (!is.list(resultado_calibracion)) stop("resultado_calibracion debe ser una lista.", call. = FALSE)
  requeridos <- c("resultado_coherencia", "calibracion_train", "politica_seleccionada", "decision_test_calibrada")
  faltantes <- requeridos[!requeridos %in% names(resultado_calibracion)]
  if (length(faltantes) > 0) stop("Faltan elementos en resultado_calibracion: ", paste(faltantes, collapse = ", "), call. = FALSE)

  dir.create(file.path(salida_dir, "modelos"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(salida_dir, "frontera"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(salida_dir, "metricas"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(salida_dir, "reportes"), recursive = TRUE, showWarnings = FALSE)

  rc <- resultado_calibracion$resultado_coherencia
  calibracion <- resultado_calibracion$calibracion_train
  politica_prudente <- resultado_calibracion$politica_seleccionada
  decision_controlada <- rc$decision_test
  decision_prudente <- resultado_calibracion$decision_test_calibrada

  politica_balanceada <- seleccionar_politica_balanceada_coherencia(calibracion)
  decision_balanceada <- aplicar_politica_coherencia_visual_calibrada(
    rc$pred_test,
    politica_balanceada,
    umbral_prob = 0.55,
    umbral_margen = 0.10,
    umbral_acuerdo = 0.60,
    balance_minimo = 2,
    usar_regla_critica_o = TRUE
  )

  comparativo <- rbind(
    resumir_politica_coherencia_visual(decision_controlada, "controlada"),
    resumir_politica_coherencia_visual(decision_balanceada, "balanceada_calibrada"),
    resumir_politica_coherencia_visual(decision_prudente, "prudente_calibrada")
  )
  rownames(comparativo) <- NULL

  pesos <- if (!is.null(rc$pesos_familias)) {
    data.frame(familia_visual = names(rc$pesos_familias), peso = as.numeric(rc$pesos_familias), stringsAsFactors = FALSE)
  } else {
    data.frame(familia_visual = character(), peso = numeric(), stringsAsFactors = FALSE)
  }

  objeto <- list(
    nombre = "DermAppVisual.DSNeuralRNAS",
    version_consolidacion = "0.2.0",
    alcance = "Exploratorio computacional no clinico",
    base_operativa = "DERM12345 derivada PNG 128x128",
    enfoque = "matriz de coherencia visual multirrepresentacional DSNeuralRNAS",
    modelo = rc$modelo,
    pesos_familias = pesos,
    metricas_globales_test = rc$metricas_test$global,
    metricas_por_clase_test = rc$metricas_test$por_clase,
    metricas_familias_test = rc$metricas_familias_test,
    calibracion_train = calibracion,
    politica_prudente = politica_prudente,
    politica_balanceada = politica_balanceada,
    comparativo_politicas_test = comparativo,
    decision_test_prudente = decision_prudente,
    decision_test_balanceada = decision_balanceada,
    decision_test_controlada = decision_controlada,
    fecha_consolidacion = Sys.time()
  )

  ruta_modelo <- file.path(salida_dir, "modelos", nombre_modelo)
  ruta_comparativo <- file.path(salida_dir, "frontera", "comparativo_politicas_coherencia_visual_v020.csv")
  ruta_balanceada <- file.path(salida_dir, "frontera", "politica_balanceada_coherencia_visual_v020.csv")
  ruta_decision_balanceada <- file.path(salida_dir, "frontera", "politica_coherencia_visual_test_balanceada_v020.csv")
  ruta_decision_prudente <- file.path(salida_dir, "frontera", "politica_coherencia_visual_test_prudente_v020.csv")
  ruta_pesos <- file.path(salida_dir, "metricas", "pesos_representaciones_consolidados_v020.csv")
  ruta_reporte <- file.path(salida_dir, "reportes", "reporte_consolidacion_coherencia_visual_v020.md")

  saveRDS(objeto, ruta_modelo)
  utils::write.csv(comparativo, ruta_comparativo, row.names = FALSE)
  utils::write.csv(politica_balanceada, ruta_balanceada, row.names = FALSE)
  utils::write.csv(decision_balanceada, ruta_decision_balanceada, row.names = FALSE)
  utils::write.csv(decision_prudente, ruta_decision_prudente, row.names = FALSE)
  utils::write.csv(pesos, ruta_pesos, row.names = FALSE)

  generar_reporte_consolidacion_coherencia_visual(objeto, archivo = ruta_reporte)

  invisible(list(
    objeto_consolidado = objeto,
    ruta_modelo = ruta_modelo,
    ruta_comparativo = ruta_comparativo,
    ruta_reporte = ruta_reporte
  ))
}

#' Generar reporte de consolidacion de coherencia visual
#'
#' Escribe un reporte markdown con la lectura metodologica del modelo calibrado.
#'
#' @param objeto Objeto producido por `consolidar_modelo_coherencia_visual()`.
#' @param archivo Ruta del reporte markdown.
#' @return Ruta del reporte generado.
#' @export
generar_reporte_consolidacion_coherencia_visual <- function(objeto,
                                                            archivo = "outputs/reportes/reporte_consolidacion_coherencia_visual_v020.md") {
  dir.create(dirname(archivo), recursive = TRUE, showWarnings = FALSE)

  comparativo <- objeto$comparativo_politicas_test
  pesos <- objeto$pesos_familias
  politica_prudente <- objeto$politica_prudente
  politica_balanceada <- objeto$politica_balanceada

  lineas <- c(
    "# Consolidacion DermAppVisual.DSNeuralRNAS v0.2.0",
    "",
    "## Alcance",
    "DermAppVisual.DSNeuralRNAS se consolida como un modelo exploratorio computacional no clinico. Su objetivo no es emitir diagnostico medico, sino organizar evidencias visuales, coherencia multirrepresentacional, politica adaptativa y frontera de revision.",
    "",
    "## Base operativa",
    "La base de trabajo recomendada es la version derivada PNG 128x128, conservando los JPEG originales como fuente primaria. Esta decision mejora la reproducibilidad y reduce el costo computacional del flujo local.",
    "",
    "## Representaciones visuales DSNeuralRNAS",
    "El modelo integra familias visuales internas: color, forma, borde, textura y contraste. Cada familia aporta una evidencia parcial que se integra mediante una matriz de coherencia visual.",
    "",
    "## Pesos consolidados por familia visual",
    paste(capture.output(print(pesos)), collapse = "\n"),
    "",
    "## Politica prudente seleccionada",
    paste(capture.output(print(politica_prudente[, intersect(names(politica_prudente), c("umbral_prob_estable", "umbral_margen_estable", "accuracy_aceptadas", "cobertura_aceptadas", "n_errores_aceptados", "score_prudente", "seleccion_observacion")), drop = FALSE])), collapse = "\n"),
    "",
    "## Politica balanceada alternativa",
    paste(capture.output(print(politica_balanceada[, intersect(names(politica_balanceada), c("umbral_prob_estable", "umbral_margen_estable", "accuracy_aceptadas", "cobertura_aceptadas", "n_errores_aceptados", "score_prudente", "seleccion_observacion")), drop = FALSE])), collapse = "\n"),
    "",
    "## Comparativo de politicas en test",
    paste(capture.output(print(comparativo)), collapse = "\n"),
    "",
    "## Lectura metodologica",
    "La politica controlada acepta mas casos, pero mantiene mayor numero de errores aceptados. La politica prudente calibrada reduce los errores aceptados y eleva la confiabilidad de la zona de decision aceptada, a costa de aumentar la frontera de revision. La politica balanceada queda como alternativa operativa cuando se necesite mayor cobertura con prudencia moderada.",
    "",
    "## Decision de consolidacion",
    "La version 0.2.0 conserva como objeto principal el modelo de coherencia visual calibrado. El resultado central no es solo una clase predicha, sino una decision trazable: representaciones visuales, pesos, coherencia, estabilidad, politica y frontera.",
    "",
    "## Advertencia de uso",
    "Este modelo tiene alcance academico, exploratorio y computacional. No debe usarse como diagnostico clinico ni sustituir la evaluacion de profesionales de salud."
  )

  writeLines(lineas, archivo, useBytes = TRUE)
  archivo
}
