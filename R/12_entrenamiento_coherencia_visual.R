#' Entrenar DermAppVisual con matriz de coherencia visual
#'
#' Ejecuta el flujo DSNeuralRNAS multirrepresentacional: matriz visual,
#' representaciones parciales, coherencia conjunta, politica adaptativa,
#' frontera de revision, trazabilidad y reporte. Desde la version 0.1.6 puede
#' activar ponderacion interna por familia visual, usando el desempeno observado
#' en entrenamiento para asignar mayor peso a las representaciones mas coherentes.
#'
#' @param ruta_base Carpeta local con estructura DERM12345 o base PNG128 derivada.
#' @param salida_dir Carpeta de salidas.
#' @param modo_rapido Si `TRUE`, reduce muestra por split y clase.
#' @param n_por_clase_rapido Maximo por clase y split en modo rapido.
#' @param grilla_bloques Grilla para rasgos por bloques.
#' @param tamano_trabajo Tamaño de trabajo en memoria. Use `NULL` si la base ya es PNG128.
#' @param ponderar_familias Si `TRUE`, calcula pesos DSNeuralRNAS por familia
#'   visual a partir de metricas internas de entrenamiento.
#' @param metodo_ponderacion Indicador usado para ponderar familias: `macro_f1`,
#'   `balanced_accuracy` o `accuracy`.
#' @param potencia_ponderacion Potencia aplicada al indicador de familia.
#' @param peso_min_familia Peso minimo relativo antes de normalizar.
#' @param usar_prior_visual Si `TRUE`, combina metricas internas con un prior
#'   metodologico de coherencia visual por familia.
#' @param prior_familias Vector nombrado con prior visual por familia.
#' @param potencia_prior Potencia aplicada al prior visual.
#' @param umbral_prob Umbral de coherencia dominante.
#' @param umbral_margen Umbral de diferencia entre coherencias.
#' @param umbral_acuerdo Umbral de acuerdo entre representaciones.
#' @param politica_controlada Si `TRUE`, agrega control por empate y conflicto visual.
#' @param politica_critica Si `TRUE`, agrega control de coherencia alta sensible.
#' @param balance_minimo Diferencia minima de votos visuales para aceptar
#'   decisiones con margen sensible.
#' @param umbral_prob_estable Umbral para aceptar coherencia alta como estable.
#' @param umbral_margen_estable Umbral de margen para aceptar coherencia alta como estable.
#' @param usar_regla_critica_o Si `TRUE`, probabilidad moderada o margen sensible envian a frontera.
#' @param semilla Semilla reproducible.
#' @return Lista con modelo, metricas, decisiones y salidas centrales.
#' @export
entrenar_derm12345_coherencia_visual <- function(ruta_base,
                                                 salida_dir = "outputs",
                                                 modo_rapido = TRUE,
                                                 n_por_clase_rapido = 300,
                                                 grilla_bloques = 4,
                                                 tamano_trabajo = NULL,
                                                 ponderar_familias = TRUE,
                                                 metodo_ponderacion = "macro_f1",
                                                 potencia_ponderacion = 2,
                                                 peso_min_familia = 0.05,
                                                 usar_prior_visual = FALSE,
                                                 prior_familias = c(color = 0.18, forma = 0.22, borde = 0.24, textura = 0.22, contraste = 0.14),
                                                 potencia_prior = 1,
                                                 umbral_prob = 0.55,
                                                 umbral_margen = 0.10,
                                                 umbral_acuerdo = 0.60,
                                                 politica_controlada = FALSE,
                                                 politica_critica = FALSE,
                                                 balance_minimo = 2,
                                                 umbral_prob_estable = 0.62,
                                                 umbral_margen_estable = 0.22,
                                                 usar_regla_critica_o = TRUE,
                                                 semilla = 123) {
  if (exists("crear_directorios_salida", mode = "function")) {
    crear_directorios_salida(salida_dir)
  } else {
    dir.create(salida_dir, recursive = TRUE, showWarnings = FALSE)
    for (sub in c("matrices", "modelos", "metricas", "frontera", "adtr", "reportes")) {
      dir.create(file.path(salida_dir, sub), recursive = TRUE, showWarnings = FALSE)
    }
  }

  log_msg <- function(...) message(format(Sys.time(), "%H:%M:%S"), " | ", ...)

  log_msg("Leyendo estructura local DERM12345 para coherencia visual...")
  metadata <- crear_metadata_local_derm12345(ruta_base)

  if (isTRUE(modo_rapido)) {
    log_msg("Modo rapido activo: reduciendo muestra a ", n_por_clase_rapido, " por split y clase binaria.")
    metadata <- reducir_muestra_local_derm12345(metadata, n_por_clase_binaria = n_por_clase_rapido, semilla = semilla)
  }

  metadata_bin <- metadata[metadata$clase_binaria %in% c("benign", "malignant"), , drop = FALSE]
  log_msg("Imagenes disponibles: ", nrow(metadata), "; binarias: ", nrow(metadata_bin))
  log_msg("Distribucion binaria:")
  print(table(metadata_bin$split, metadata_bin$clase_binaria))

  train <- metadata_bin[metadata_bin$split == "train", , drop = FALSE]
  test <- metadata_bin[metadata_bin$split == "test", , drop = FALSE]
  if (nrow(train) == 0 || nrow(test) == 0) stop("Se requieren imagenes train y test.", call. = FALSE)

  log_msg("Construyendo matriz visual train...")
  matriz_train <- construir_matriz_visual(
    train,
    grilla_bloques = grilla_bloques,
    tamano_trabajo = tamano_trabajo,
    mostrar_progreso = TRUE,
    nombre_etapa = "matriz visual train coherencia"
  )

  log_msg("Construyendo matriz visual test...")
  matriz_test <- construir_matriz_visual(
    test,
    grilla_bloques = grilla_bloques,
    tamano_trabajo = tamano_trabajo,
    mostrar_progreso = TRUE,
    nombre_etapa = "matriz visual test coherencia"
  )

  log_msg("Entrenando representaciones DSNeuralRNAS por familia visual...")
  modelo <- entrenar_coherencia_visual_ds(matriz_train)
  log_msg("Representaciones activas: ", paste(names(modelo$modelos), collapse = ", "))

  log_msg("Evaluando coherencia interna por familia visual...")
  pred_train_uniforme <- predecir_coherencia_visual_ds(modelo, matriz_train)
  metricas_familias_train <- evaluar_representaciones_visual_ds(pred_train_uniforme)

  pesos_familias <- modelo$pesos
  if (isTRUE(ponderar_familias)) {
    if (isTRUE(usar_prior_visual)) {
      pesos_familias <- calcular_pesos_familias_visual_ds_controlado(
        metricas_familias_train,
        metodo = metodo_ponderacion,
        prior_familias = prior_familias,
        potencia = potencia_ponderacion,
        potencia_prior = potencia_prior,
        peso_min = peso_min_familia
      )
    } else {
      pesos_familias <- calcular_pesos_familias_visual_ds(
        metricas_familias_train,
        metodo = metodo_ponderacion,
        peso_min = peso_min_familia,
        potencia = potencia_ponderacion
      )
    }
    modelo <- actualizar_pesos_coherencia_visual_ds(
      modelo,
      pesos = pesos_familias,
      metodo_pesos = paste0(ifelse(isTRUE(usar_prior_visual), "ponderado_controlado_por_", "ponderado_por_"), metodo_ponderacion)
    )
    log_msg("Pesos DSNeuralRNAS por familia visual:")
    print(data.frame(familia_visual = names(modelo$pesos), peso = round(as.numeric(modelo$pesos), 4)))
  } else {
    log_msg("Ponderacion desactivada: se conservan pesos uniformes.")
  }

  if (isTRUE(politica_controlada)) log_msg("Politica controlada activa: conflicto visual, empate y balance de votos.")
  if (isTRUE(politica_critica)) log_msg("Politica critica activa: coherencia alta sensible por probabilidad o margen.")
  log_msg("Prediciendo por coherencia visual integrada...")
  pred_train <- predecir_coherencia_visual_ds(modelo, matriz_train)
  pred_test <- predecir_coherencia_visual_ds(modelo, matriz_test)

  if (isTRUE(politica_critica)) {
    decision_train <- aplicar_politica_coherencia_visual_critica(
      pred_train,
      umbral_prob = umbral_prob,
      umbral_margen = umbral_margen,
      umbral_acuerdo = umbral_acuerdo,
      balance_minimo = balance_minimo,
      umbral_prob_estable = umbral_prob_estable,
      umbral_margen_estable = umbral_margen_estable,
      usar_regla_o = usar_regla_critica_o
    )
    decision_test <- aplicar_politica_coherencia_visual_critica(
      pred_test,
      umbral_prob = umbral_prob,
      umbral_margen = umbral_margen,
      umbral_acuerdo = umbral_acuerdo,
      balance_minimo = balance_minimo,
      umbral_prob_estable = umbral_prob_estable,
      umbral_margen_estable = umbral_margen_estable,
      usar_regla_o = usar_regla_critica_o
    )
  } else if (isTRUE(politica_controlada)) {
    decision_train <- aplicar_politica_coherencia_visual_controlada(
      pred_train,
      umbral_prob = umbral_prob,
      umbral_margen = umbral_margen,
      umbral_acuerdo = umbral_acuerdo,
      balance_minimo = balance_minimo
    )
    decision_test <- aplicar_politica_coherencia_visual_controlada(
      pred_test,
      umbral_prob = umbral_prob,
      umbral_margen = umbral_margen,
      umbral_acuerdo = umbral_acuerdo,
      balance_minimo = balance_minimo
    )
  } else {
    decision_train <- aplicar_politica_coherencia_visual(
      pred_train,
      umbral_prob = umbral_prob,
      umbral_margen = umbral_margen,
      umbral_acuerdo = umbral_acuerdo
    )
    decision_test <- aplicar_politica_coherencia_visual(
      pred_test,
      umbral_prob = umbral_prob,
      umbral_margen = umbral_margen,
      umbral_acuerdo = umbral_acuerdo
    )
  }

  metricas_train <- calcular_metricas_binarias(pred_train)
  metricas_test <- calcular_metricas_binarias(pred_test)
  metricas_familias_test <- evaluar_representaciones_visual_ds(pred_test)
  matriz_coherencia <- construir_matriz_coherencia_multirrepresentacional(modelo, metricas_familias_test)
  frontera_test <- detectar_frontera_revision_visual(decision_test)
  trazabilidad_test <- construir_trazabilidad_adtr_visual(
    decision_test,
    matriz_visual = matriz_test,
    rasgos_clave = c("brillo_media", "contraste_brillo", "saturacion_media", "asimetria_izq_der", "variabilidad_bloques")
  )

  ruta_modelo <- file.path(salida_dir, "modelos", "modelo_coherencia_visual_derm12345.rds")
  ruta_reporte <- file.path(salida_dir, "reportes", "reporte_coherencia_visual_derm12345.md")

  saveRDS(modelo, ruta_modelo)
  utils::write.csv(metadata, file.path(salida_dir, "matrices", "metadata_local_derm12345_coherencia.csv"), row.names = FALSE)
  utils::write.csv(matriz_train, file.path(salida_dir, "matrices", "matriz_visual_train_coherencia.csv"), row.names = FALSE)
  utils::write.csv(matriz_test, file.path(salida_dir, "matrices", "matriz_visual_test_coherencia.csv"), row.names = FALSE)
  utils::write.csv(matriz_coherencia, file.path(salida_dir, "matrices", "matriz_coherencia_visual_multirrepresentacional.csv"), row.names = FALSE)
  utils::write.csv(pred_test, file.path(salida_dir, "metricas", "predicciones_coherencia_test.csv"), row.names = FALSE)
  utils::write.csv(metricas_train$global, file.path(salida_dir, "metricas", "metricas_globales_coherencia_train.csv"), row.names = FALSE)
  utils::write.csv(metricas_test$global, file.path(salida_dir, "metricas", "metricas_globales_coherencia_test.csv"), row.names = FALSE)
  utils::write.csv(metricas_test$por_clase, file.path(salida_dir, "metricas", "metricas_por_clase_coherencia_test.csv"), row.names = FALSE)
  utils::write.csv(metricas_test$matriz_confusion, file.path(salida_dir, "metricas", "matriz_confusion_coherencia_test.csv"))
  utils::write.csv(metricas_familias_train, file.path(salida_dir, "metricas", "metricas_representaciones_train.csv"), row.names = FALSE)
  utils::write.csv(metricas_familias_test, file.path(salida_dir, "metricas", "metricas_representaciones_test.csv"), row.names = FALSE)
  utils::write.csv(data.frame(familia_visual = names(modelo$pesos), peso = as.numeric(modelo$pesos)), file.path(salida_dir, "metricas", "pesos_representaciones_dsneuralrnas.csv"), row.names = FALSE)
  utils::write.csv(decision_test, file.path(salida_dir, "frontera", "politica_coherencia_visual_test.csv"), row.names = FALSE)
  resumen_control <- resumir_control_errores_coherencia(decision_test)
  resumen_control_df <- data.frame(
    n_total = resumen_control$n_total,
    n_aceptadas = resumen_control$n_aceptadas,
    n_frontera = resumen_control$n_frontera,
    n_errores_aceptados = resumen_control$n_errores_aceptados,
    n_errores_frontera = resumen_control$n_errores_frontera,
    accuracy_aceptadas = resumen_control$accuracy_aceptadas,
    accuracy_frontera = resumen_control$accuracy_frontera
  )
  utils::write.csv(resumen_control_df, file.path(salida_dir, "frontera", "resumen_control_errores_coherencia.csv"), row.names = FALSE)
  utils::write.csv(frontera_test, file.path(salida_dir, "frontera", "casos_frontera_coherencia_visual_test.csv"), row.names = FALSE)
  utils::write.csv(trazabilidad_test, file.path(salida_dir, "adtr", "trazabilidad_adtr_coherencia_visual_test.csv"), row.names = FALSE)

  generar_reporte_tecnico_visual(metricas_test, decision_test, coherencia = matriz_coherencia, archivo = ruta_reporte)

  log_msg("Entrenamiento por coherencia visual finalizado.")
  log_msg("Modelo: ", ruta_modelo)
  log_msg("Reporte: ", ruta_reporte)
  log_msg("Metricas test:")
  print(metricas_test$global)
  log_msg("Metricas por clase test:")
  print(metricas_test$por_clase)
  log_msg("Metricas por representacion visual:")
  print(metricas_familias_test)
  log_msg("Pesos finales por representacion visual:")
  print(data.frame(familia_visual = names(modelo$pesos), peso = round(as.numeric(modelo$pesos), 4)))
  log_msg("Zonas de decision test:")
  print(table(decision_test$zona_decision))
  log_msg("Resumen control de errores por zona:")
  print(resumen_control_df)

  invisible(list(
    metadata = metadata,
    matriz_train = matriz_train,
    matriz_test = matriz_test,
    modelo = modelo,
    pesos_familias = modelo$pesos,
    metricas_familias_train = metricas_familias_train,
    pred_train = pred_train,
    pred_test = pred_test,
    decision_train = decision_train,
    decision_test = decision_test,
    metricas_train = metricas_train,
    metricas_test = metricas_test,
    metricas_familias_test = metricas_familias_test,
    matriz_coherencia = matriz_coherencia,
    frontera_test = frontera_test,
    trazabilidad_test = trazabilidad_test,
    resumen_control = resumen_control,
    ruta_modelo = ruta_modelo,
    ruta_reporte = ruta_reporte
  ))
}
