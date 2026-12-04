#' Ejecutar analisis completo sobre base PNG 128x128
#'
#' Ejecuta la ruta metodologica completa de DermAppVisual.DSNeuralRNAS sobre
#' toda la base local derivada a PNG 128x128. A diferencia de los ensayos
#' previos, esta funcion desactiva el modo rapido y usa todas las imagenes
#' binarias disponibles en los splits train y test. El flujo conserva el enfoque
#' DSNeuralRNAS: matriz visual, familias visuales, pesos de coherencia,
#' politica controlada, calibracion critica y consolidacion de politicas.
#'
#' @param ruta_base_png128 Carpeta local de la base DERM12345 convertida a PNG
#'   128x128, conservando carpetas train/test y subclases.
#' @param salida_dir Carpeta de salidas para el analisis completo.
#' @param grilla_bloques Numero de bloques por eje usado para rasgos visuales.
#' @param tamano_trabajo Tamano interno de trabajo. Use `NULL` si la base ya
#'   esta en PNG 128x128.
#' @param semilla Semilla reproducible.
#' @param grilla_prob_estable Vector de umbrales candidatos de probabilidad
#'   estable para calibracion.
#' @param grilla_margen_estable Vector de umbrales candidatos de margen estable
#'   para calibracion.
#' @param accuracy_min_prudente Exactitud minima deseada para politica prudente.
#' @param cobertura_min_prudente Cobertura minima deseada para politica prudente.
#' @param frontera_max_prudente Frontera maxima tolerada para politica prudente.
#' @param accuracy_min_balanceada Exactitud minima deseada para politica
#'   balanceada.
#' @param cobertura_min_balanceada Cobertura minima deseada para politica
#'   balanceada.
#' @param frontera_max_balanceada Frontera maxima tolerada para politica
#'   balanceada.
#' @return Lista con resultado de coherencia, calibracion, politicas y objeto
#'   consolidado para base completa.
#' @export
ejecutar_analisis_base_completa_png128 <- function(ruta_base_png128 = Sys.getenv("DERMAPP_PNG128_DIR", unset = ""),
                                                   salida_dir = "outputs_base_completa",
                                                   grilla_bloques = 4,
                                                   tamano_trabajo = NULL,
                                                   semilla = 123,
                                                   grilla_prob_estable = seq(0.56, 0.68, by = 0.02),
                                                   grilla_margen_estable = seq(0.16, 0.30, by = 0.02),
                                                   accuracy_min_prudente = 0.85,
                                                   cobertura_min_prudente = 0.30,
                                                   frontera_max_prudente = 0.70,
                                                   accuracy_min_balanceada = 0.82,
                                                   cobertura_min_balanceada = 0.50,
                                                   frontera_max_balanceada = 0.65) {
  log_msg <- function(...) message(format(Sys.time(), "%H:%M:%S"), " | ", ...)

  if (!dir.exists(ruta_base_png128)) {
    stop("No existe ruta_base_png128: ", ruta_base_png128, call. = FALSE)
  }

  dir.create(salida_dir, recursive = TRUE, showWarnings = FALSE)
  for (sub in c("matrices", "modelos", "metricas", "frontera", "adtr", "reportes", "control")) {
    dir.create(file.path(salida_dir, sub), recursive = TRUE, showWarnings = FALSE)
  }

  log_msg("Iniciando analisis completo DermAppVisual.DSNeuralRNAS sobre PNG 128x128.")
  log_msg("Ruta base: ", ruta_base_png128)
  log_msg("Salida: ", salida_dir)
  log_msg("Modo rapido desactivado: se procesaran todas las imagenes binarias disponibles.")

  tiempo_inicio <- Sys.time()

  resultado_coherencia <- entrenar_derm12345_coherencia_visual(
    ruta_base = ruta_base_png128,
    salida_dir = salida_dir,
    modo_rapido = FALSE,
    n_por_clase_rapido = 300,
    grilla_bloques = grilla_bloques,
    tamano_trabajo = tamano_trabajo,
    ponderar_familias = TRUE,
    metodo_ponderacion = "macro_f1",
    potencia_ponderacion = 2,
    peso_min_familia = 0.05,
    usar_prior_visual = TRUE,
    prior_familias = c(color = 0.18, forma = 0.22, borde = 0.24, textura = 0.22, contraste = 0.14),
    potencia_prior = 1,
    umbral_prob = 0.55,
    umbral_margen = 0.10,
    umbral_acuerdo = 0.60,
    politica_controlada = TRUE,
    politica_critica = FALSE,
    balance_minimo = 2,
    semilla = semilla
  )

  log_msg("Calibrando politica critica con train completo...")
  calibracion_train <- calibrar_umbral_coherencia_visual_critica(
    resultado_coherencia$pred_train,
    grilla_prob_estable = grilla_prob_estable,
    grilla_margen_estable = grilla_margen_estable,
    umbral_prob = 0.55,
    umbral_margen = 0.10,
    umbral_acuerdo = 0.60,
    balance_minimo = 2,
    usar_regla_critica_o = TRUE
  )

  politica_prudente <- seleccionar_politica_coherencia_critica(
    calibracion_train,
    accuracy_min_aceptadas = accuracy_min_prudente,
    cobertura_min_aceptadas = cobertura_min_prudente,
    frontera_max = frontera_max_prudente,
    criterio = "prudente"
  )

  politica_balanceada <- seleccionar_politica_balanceada_coherencia(
    calibracion_train,
    accuracy_min_aceptadas = accuracy_min_balanceada,
    cobertura_min_aceptadas = cobertura_min_balanceada,
    frontera_max = frontera_max_balanceada
  )

  decision_test_prudente <- aplicar_politica_coherencia_visual_calibrada(
    resultado_coherencia$pred_test,
    politica_prudente,
    umbral_prob = 0.55,
    umbral_margen = 0.10,
    umbral_acuerdo = 0.60,
    balance_minimo = 2,
    usar_regla_critica_o = TRUE
  )

  decision_test_balanceada <- aplicar_politica_coherencia_visual_calibrada(
    resultado_coherencia$pred_test,
    politica_balanceada,
    umbral_prob = 0.55,
    umbral_margen = 0.10,
    umbral_acuerdo = 0.60,
    balance_minimo = 2,
    usar_regla_critica_o = TRUE
  )

  comparativo_test <- rbind(
    resumir_politica_coherencia_visual(resultado_coherencia$decision_test, "controlada_base_completa"),
    resumir_politica_coherencia_visual(decision_test_balanceada, "balanceada_base_completa"),
    resumir_politica_coherencia_visual(decision_test_prudente, "prudente_base_completa")
  )
  rownames(comparativo_test) <- NULL

  pesos <- data.frame(
    familia_visual = names(resultado_coherencia$pesos_familias),
    peso = as.numeric(resultado_coherencia$pesos_familias),
    stringsAsFactors = FALSE
  )

  tiempo_fin <- Sys.time()
  resumen_ejecucion <- data.frame(
    ruta_base_png128 = ruta_base_png128,
    salida_dir = salida_dir,
    n_metadata = nrow(resultado_coherencia$metadata),
    n_train = nrow(resultado_coherencia$matriz_train),
    n_test = nrow(resultado_coherencia$matriz_test),
    grilla_bloques = grilla_bloques,
    inicio = as.character(tiempo_inicio),
    fin = as.character(tiempo_fin),
    duracion_minutos = as.numeric(difftime(tiempo_fin, tiempo_inicio, units = "mins")),
    stringsAsFactors = FALSE
  )

  objeto_base_completa <- list(
    nombre = "DermAppVisual.DSNeuralRNAS",
    version_consolidacion = "0.2.1",
    alcance = "Exploratorio computacional no clinico",
    base_operativa = "DERM12345 derivada PNG 128x128 completa binaria",
    enfoque = "matriz de coherencia visual multirrepresentacional DSNeuralRNAS sobre base completa",
    resumen_ejecucion = resumen_ejecucion,
    modelo = resultado_coherencia$modelo,
    pesos_familias = pesos,
    metricas_globales_test = resultado_coherencia$metricas_test$global,
    metricas_por_clase_test = resultado_coherencia$metricas_test$por_clase,
    metricas_familias_train = resultado_coherencia$metricas_familias_train,
    metricas_familias_test = resultado_coherencia$metricas_familias_test,
    calibracion_train = calibracion_train,
    politica_prudente = politica_prudente,
    politica_balanceada = politica_balanceada,
    comparativo_politicas_test = comparativo_test,
    decision_test_controlada = resultado_coherencia$decision_test,
    decision_test_balanceada = decision_test_balanceada,
    decision_test_prudente = decision_test_prudente,
    fecha_consolidacion = Sys.time()
  )

  rutas <- guardar_consolidacion_base_completa_png128(
    objeto_base_completa,
    salida_dir = salida_dir
  )

  resultado <- list(
    resultado_coherencia = resultado_coherencia,
    calibracion_train = calibracion_train,
    politica_prudente = politica_prudente,
    politica_balanceada = politica_balanceada,
    decision_test_prudente = decision_test_prudente,
    decision_test_balanceada = decision_test_balanceada,
    comparativo_test = comparativo_test,
    objeto_base_completa = objeto_base_completa,
    resumen_ejecucion = resumen_ejecucion,
    rutas = rutas
  )

  saveRDS(resultado, file.path(salida_dir, "modelos", "resultado_analisis_base_completa_v021.rds"))

  log_msg("Analisis completo finalizado.")
  log_msg("Modelo base completa: ", rutas$modelo)
  log_msg("Comparativo base completa:")
  print(comparativo_test)
  log_msg("Resumen de ejecucion:")
  print(resumen_ejecucion)

  invisible(resultado)
}

#' Guardar consolidacion de base completa PNG128
#'
#' Exporta el objeto consolidado de base completa con nombres propios de la
#' version 0.2.1.
#'
#' @param objeto Objeto consolidado producido por
#'   `ejecutar_analisis_base_completa_png128()`.
#' @param salida_dir Carpeta de salidas.
#' @return Lista de rutas generadas.
#' @export
guardar_consolidacion_base_completa_png128 <- function(objeto,
                                                       salida_dir = "outputs_base_completa") {
  dir.create(file.path(salida_dir, "modelos"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(salida_dir, "frontera"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(salida_dir, "metricas"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(salida_dir, "reportes"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(salida_dir, "control"), recursive = TRUE, showWarnings = FALSE)

  ruta_modelo <- file.path(salida_dir, "modelos", "modelo_dermappvisual_base_completa_png128_v021.rds")
  ruta_comparativo <- file.path(salida_dir, "frontera", "comparativo_politicas_base_completa_v021.csv")
  ruta_calibracion <- file.path(salida_dir, "frontera", "calibracion_train_base_completa_v021.csv")
  ruta_prudente <- file.path(salida_dir, "frontera", "politica_prudente_base_completa_v021.csv")
  ruta_balanceada <- file.path(salida_dir, "frontera", "politica_balanceada_base_completa_v021.csv")
  ruta_decision_prudente <- file.path(salida_dir, "frontera", "decision_test_prudente_base_completa_v021.csv")
  ruta_decision_balanceada <- file.path(salida_dir, "frontera", "decision_test_balanceada_base_completa_v021.csv")
  ruta_pesos <- file.path(salida_dir, "metricas", "pesos_familias_base_completa_v021.csv")
  ruta_resumen <- file.path(salida_dir, "control", "resumen_ejecucion_base_completa_v021.csv")
  ruta_reporte <- file.path(salida_dir, "reportes", "reporte_base_completa_png128_v021.md")

  saveRDS(objeto, ruta_modelo)
  utils::write.csv(objeto$comparativo_politicas_test, ruta_comparativo, row.names = FALSE)
  utils::write.csv(objeto$calibracion_train, ruta_calibracion, row.names = FALSE)
  utils::write.csv(objeto$politica_prudente, ruta_prudente, row.names = FALSE)
  utils::write.csv(objeto$politica_balanceada, ruta_balanceada, row.names = FALSE)
  utils::write.csv(objeto$decision_test_prudente, ruta_decision_prudente, row.names = FALSE)
  utils::write.csv(objeto$decision_test_balanceada, ruta_decision_balanceada, row.names = FALSE)
  utils::write.csv(objeto$pesos_familias, ruta_pesos, row.names = FALSE)
  utils::write.csv(objeto$resumen_ejecucion, ruta_resumen, row.names = FALSE)

  generar_reporte_base_completa_png128(objeto, archivo = ruta_reporte)

  list(
    modelo = ruta_modelo,
    comparativo = ruta_comparativo,
    calibracion = ruta_calibracion,
    politica_prudente = ruta_prudente,
    politica_balanceada = ruta_balanceada,
    decision_prudente = ruta_decision_prudente,
    decision_balanceada = ruta_decision_balanceada,
    pesos = ruta_pesos,
    resumen = ruta_resumen,
    reporte = ruta_reporte
  )
}

#' Generar reporte de analisis de base completa PNG128
#'
#' Crea un reporte markdown con resumen metodologico, tiempos, pesos y
#' comparativo de politicas para la ejecucion sobre todas las imagenes binarias.
#'
#' @param objeto Objeto consolidado de base completa.
#' @param archivo Ruta del reporte markdown.
#' @return Ruta del archivo generado.
#' @export
generar_reporte_base_completa_png128 <- function(objeto,
                                                 archivo = "outputs_base_completa/reportes/reporte_base_completa_png128_v021.md") {
  dir.create(dirname(archivo), recursive = TRUE, showWarnings = FALSE)

  escribir_tabla <- function(df) {
    if (is.null(df) || nrow(df) == 0) return("Sin datos disponibles.\n")
    utils::capture.output(print(df, row.names = FALSE))
  }

  lineas <- c(
    "# DermAppVisual.DSNeuralRNAS v0.2.1",
    "",
    "## Analisis sobre base PNG 128x128 completa",
    "",
    "Este reporte consolida la ejecucion del flujo DSNeuralRNAS sobre toda la base binaria disponible en la derivacion PNG 128x128. El alcance es exploratorio computacional y no clinico.",
    "",
    "## Resumen de ejecucion",
    "",
    "```",
    escribir_tabla(objeto$resumen_ejecucion),
    "```",
    "",
    "## Metricas globales test",
    "",
    "```",
    escribir_tabla(objeto$metricas_globales_test),
    "```",
    "",
    "## Metricas por clase test",
    "",
    "```",
    escribir_tabla(objeto$metricas_por_clase_test),
    "```",
    "",
    "## Pesos consolidados por familia visual",
    "",
    "```",
    escribir_tabla(objeto$pesos_familias),
    "```",
    "",
    "## Comparativo de politicas en test",
    "",
    "```",
    escribir_tabla(objeto$comparativo_politicas_test),
    "```",
    "",
    "## Politica prudente seleccionada",
    "",
    "```",
    escribir_tabla(objeto$politica_prudente),
    "```",
    "",
    "## Politica balanceada seleccionada",
    "",
    "```",
    escribir_tabla(objeto$politica_balanceada),
    "```",
    "",
    "## Lectura metodologica",
    "",
    "La ejecucion completa permite validar si los pesos y las politicas calibradas observadas en muestras parciales se sostienen cuando se procesa toda la base PNG 128x128. La decision aceptada debe interpretarse como una zona de mayor estabilidad visual, mientras que la frontera de revision agrupa casos sensibles, ambiguos o con menor separacion entre evidencias.",
    "",
    "La politica balanceada busca mayor cobertura operativa. La politica prudente busca reducir errores aceptados aunque aumente la frontera. Ambas pertenecen al mismo modelo de coherencia visual DSNeuralRNAS y no implican tecnicas externas."
  )

  writeLines(unlist(lineas), con = archivo, useBytes = TRUE)
  archivo
}
