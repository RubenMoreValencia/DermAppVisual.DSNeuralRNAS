#' Definir familias de representacion visual DSNeuralRNAS
#'
#' Construye una lista de familias de rasgos visuales a partir de una matriz
#' visual previamente extraida. La funcion no introduce tecnicas externas:
#' organiza los rasgos disponibles en representaciones comparables de color,
#' forma, borde, textura, contraste y decision/frontera.
#'
#' @param matriz_visual Data frame producido por `construir_matriz_visual()`.
#' @param incluir_decision Si `TRUE`, incluye familia de margen/frontera cuando
#'   las columnas necesarias esten disponibles.
#' @return Lista nombrada; cada elemento contiene un vector de columnas.
#' @export
obtener_familias_representacion_visual <- function(matriz_visual,
                                                   incluir_decision = TRUE) {
  if (!is.data.frame(matriz_visual)) stop("matriz_visual debe ser un data.frame.", call. = FALSE)
  rasgos <- columnas_rasgos_numericos(matriz_visual)

  seleccionar <- function(patron) {
    unique(rasgos[grepl(patron, rasgos, ignore.case = TRUE)])
  }

  familias <- list(
    color = seleccionar("^(rgb_|saturacion_|brillo_)"),
    forma = unique(c(
      seleccionar("asimetria|centro|perifer|bloque_"),
      seleccionar("variabilidad_bloques")
    )),
    borde = unique(c(
      seleccionar("borde|perifer|asimetria"),
      seleccionar("bloque_1_|bloque_4_|_1_brillo|_4_brillo")
    )),
    textura = unique(c(
      seleccionar("textura|rugos|variabilidad|_sd$|brillo_sd|rgb_.*_sd|saturacion_sd"),
      seleccionar("bloque_.*_sd")
    )),
    contraste = seleccionar("contraste|brillo_p25|brillo_p75|rgb_.*_min|rgb_.*_max")
  )

  if (isTRUE(incluir_decision)) {
    decision <- seleccionar("prob_|dist_|margen|coherencia_|conflicto|acuerdo")
    if (length(decision) > 0) familias$decision_frontera <- decision
  }

  familias <- familias[vapply(familias, length, integer(1)) > 0]
  familias
}

#' Resumir familias de representacion visual
#'
#' @param familias Lista producida por `obtener_familias_representacion_visual()`.
#' @return Data frame con nombre de familia y numero de rasgos.
#' @export
resumir_familias_representacion_visual <- function(familias) {
  if (!is.list(familias) || length(familias) == 0) {
    return(data.frame(familia_visual = character(), n_rasgos = integer(), rasgos = character()))
  }
  data.frame(
    familia_visual = names(familias),
    n_rasgos = vapply(familias, length, integer(1)),
    rasgos = vapply(familias, function(x) paste(x, collapse = "; "), character(1)),
    stringsAsFactors = FALSE
  )
}

#' Calcular pesos DSNeuralRNAS para familias visuales
#'
#' Calcula pesos de integracion a partir del desempeno observado por familia
#' visual. Esta funcion no incorpora una tecnica externa: solo traduce la
#' evidencia interna de cada representacion en una politica de ponderacion
#' prudente para la matriz de coherencia visual.
#'
#' @param metricas_familias Data frame con `familia_visual`, `macro_f1`,
#'   `balanced_accuracy` o `accuracy`.
#' @param metodo Indicador base para ponderar. Por defecto `macro_f1`.
#' @param peso_min Peso minimo relativo antes de normalizar.
#' @param potencia Potencia aplicada al indicador para reforzar familias mas
#'   coherentes. Use 1 para ponderacion lineal.
#' @return Vector numerico nombrado con pesos normalizados.
#' @export
calcular_pesos_familias_visual_ds <- function(metricas_familias,
                                              metodo = "macro_f1",
                                              peso_min = 0.05,
                                              potencia = 2) {
  if (!is.data.frame(metricas_familias) || nrow(metricas_familias) == 0) {
    return(numeric())
  }
  validar_columnas(metricas_familias, "familia_visual", "metricas_familias")

  if (!metodo %in% names(metricas_familias)) {
    metodo <- intersect(c("macro_f1", "balanced_accuracy", "accuracy"), names(metricas_familias))[1]
  }
  if (is.na(metodo) || length(metodo) == 0) {
    stop("metricas_familias no contiene indicadores para calcular pesos.", call. = FALSE)
  }

  valores <- as.numeric(metricas_familias[[metodo]])
  valores[is.na(valores) | !is.finite(valores)] <- 0
  valores <- pmax(valores, peso_min)
  valores <- valores ^ potencia
  if (sum(valores) <= 0) valores <- rep(1, length(valores))
  pesos <- valores / sum(valores)
  names(pesos) <- metricas_familias$familia_visual
  pesos
}

#' Entrenar modelo de coherencia visual DSNeuralRNAS
#'
#' Entrena un conjunto de prototipos internos por familia visual. Cada familia
#' funciona como una representacion parcial comparable. La decision final se
#' calcula por coherencia de evidencias, no por un metodo externo adicional.
#'
#' @param matriz_visual_train Matriz visual de entrenamiento.
#' @param clase_col Columna de clase binaria.
#' @param familias Lista opcional de familias de rasgos. Si es `NULL`, se deriva
#'   automaticamente desde la matriz visual.
#' @param pesos Pesos opcionales por familia. Si es `NULL`, todas las familias
#'   reciben peso uniforme. Si se pasa un vector nombrado, se normaliza.
#' @param min_rasgos_familia Minimo de rasgos requeridos por familia.
#' @return Objeto de clase `modelo_coherencia_visual_ds`.
#' @export
entrenar_coherencia_visual_ds <- function(matriz_visual_train,
                                          clase_col = "clase_binaria",
                                          familias = NULL,
                                          pesos = NULL,
                                          min_rasgos_familia = 2) {
  validar_columnas(matriz_visual_train, clase_col, "matriz_visual_train")
  datos <- matriz_visual_train[matriz_visual_train[[clase_col]] %in% c("benign", "malignant"), , drop = FALSE]
  if (nrow(datos) == 0) stop("No hay datos binarios para entrenar coherencia visual.", call. = FALSE)

  if (is.null(familias)) familias <- obtener_familias_representacion_visual(datos, incluir_decision = FALSE)
  familias <- familias[vapply(familias, length, integer(1)) >= min_rasgos_familia]
  if (length(familias) == 0) stop("No hay familias visuales con rasgos suficientes.", call. = FALSE)

  modelos <- list()
  familias_validas <- list()
  for (familia in names(familias)) {
    rasgos <- intersect(familias[[familia]], names(datos))
    rasgos <- rasgos[vapply(datos[rasgos], is.numeric, logical(1))]
    if (length(rasgos) < min_rasgos_familia) next
    modelo <- tryCatch(
      entrenar_centroides_visual(datos, clase_col = clase_col, rasgos = rasgos),
      error = function(e) NULL
    )
    if (!is.null(modelo)) {
      modelos[[familia]] <- modelo
      familias_validas[[familia]] <- rasgos
    }
  }

  if (length(modelos) == 0) stop("No se pudo entrenar ninguna representacion visual.", call. = FALSE)

  if (is.null(pesos)) {
    pesos_final <- rep(1 / length(modelos), length(modelos))
    names(pesos_final) <- names(modelos)
    metodo_pesos <- "uniforme"
  } else {
    pesos_final <- pesos[names(modelos)]
    pesos_final[is.na(pesos_final)] <- 1
    if (sum(pesos_final) <= 0) pesos_final[] <- 1
    pesos_final <- pesos_final / sum(pesos_final)
    metodo_pesos <- "ponderado_dsneuralrnas"
  }

  estructura <- list(
    tipo = "coherencia_visual_dsneuralrnas",
    clase_col = clase_col,
    familias = familias_validas,
    modelos = modelos,
    pesos = pesos_final,
    metodo_pesos = metodo_pesos,
    clases = c("benign", "malignant"),
    n_entrenamiento = nrow(datos),
    resumen_familias = resumir_familias_representacion_visual(familias_validas),
    alcance = "exploratorio_no_clinico"
  )
  class(estructura) <- "modelo_coherencia_visual_ds"
  estructura
}

#' Actualizar pesos de un modelo de coherencia visual
#'
#' @param modelo Objeto creado por `entrenar_coherencia_visual_ds()`.
#' @param pesos Vector numerico nombrado por familia visual.
#' @param metodo_pesos Etiqueta metodologica de la forma de ponderacion.
#' @return Modelo de coherencia visual con pesos actualizados.
#' @export
actualizar_pesos_coherencia_visual_ds <- function(modelo,
                                                  pesos,
                                                  metodo_pesos = "ponderado_dsneuralrnas") {
  if (!inherits(modelo, "modelo_coherencia_visual_ds")) {
    stop("modelo debe provenir de entrenar_coherencia_visual_ds().", call. = FALSE)
  }
  pesos_final <- pesos[names(modelo$modelos)]
  pesos_final[is.na(pesos_final)] <- 1
  if (sum(pesos_final) <= 0) pesos_final[] <- 1
  pesos_final <- pesos_final / sum(pesos_final)
  modelo$pesos <- pesos_final
  modelo$metodo_pesos <- metodo_pesos
  modelo
}

#' Predecir por coherencia visual DSNeuralRNAS
#'
#' Calcula evidencias por familia visual e integra una decision por coherencia.
#'
#' @param modelo Objeto creado por `entrenar_coherencia_visual_ds()`.
#' @param matriz_visual Matriz visual a evaluar.
#' @return Data frame con evidencias por representacion y decision integrada.
#' @export
predecir_coherencia_visual_ds <- function(modelo, matriz_visual) {
  if (!inherits(modelo, "modelo_coherencia_visual_ds")) {
    stop("modelo debe provenir de entrenar_coherencia_visual_ds().", call. = FALSE)
  }
  if (!is.data.frame(matriz_visual)) stop("matriz_visual debe ser un data.frame.", call. = FALSE)

  pred_familias <- lapply(names(modelo$modelos), function(familia) {
    pred <- predecir_centroides_visual(modelo$modelos[[familia]], matriz_visual)
    pred$familia_visual <- familia
    pred
  })
  names(pred_familias) <- names(modelo$modelos)

  n <- nrow(matriz_visual)
  salida <- data.frame(
    id_imagen = if ("id_imagen" %in% names(matriz_visual)) matriz_visual$id_imagen else seq_len(n),
    clase_real = if (modelo$clase_col %in% names(matriz_visual)) matriz_visual[[modelo$clase_col]] else NA_character_,
    stringsAsFactors = FALSE
  )

  score_benign <- rep(0, n)
  score_malignant <- rep(0, n)
  clases_familia <- matrix(NA_character_, nrow = n, ncol = length(pred_familias))
  colnames(clases_familia) <- names(pred_familias)

  for (familia in names(pred_familias)) {
    pred <- pred_familias[[familia]]
    peso <- modelo$pesos[[familia]]
    pb <- if ("prob_benign" %in% names(pred)) pred$prob_benign else rep(NA_real_, n)
    pm <- if ("prob_malignant" %in% names(pred)) pred$prob_malignant else rep(NA_real_, n)
    pb[is.na(pb)] <- 0
    pm[is.na(pm)] <- 0
    score_benign <- score_benign + peso * pb
    score_malignant <- score_malignant + peso * pm
    clases_familia[, familia] <- pred$clase_predicha

    salida[[paste0("clase_", familia)]] <- pred$clase_predicha
    salida[[paste0("prob_benign_", familia)]] <- pb
    salida[[paste0("prob_malignant_", familia)]] <- pm
    salida[[paste0("margen_", familia)]] <- pred$margen
  }

  suma <- score_benign + score_malignant
  suma[suma == 0 | is.na(suma)] <- 1
  score_benign <- score_benign / suma
  score_malignant <- score_malignant / suma

  clase_predicha <- ifelse(score_malignant > score_benign, "malignant", "benign")
  prob_max <- pmax(score_benign, score_malignant)
  margen <- abs(score_malignant - score_benign)

  n_benign <- rowSums(clases_familia == "benign", na.rm = TRUE)
  n_malignant <- rowSums(clases_familia == "malignant", na.rm = TRUE)
  familias_a_favor_benign <- n_benign
  familias_a_favor_malignant <- n_malignant
  balance_votos <- abs(n_benign - n_malignant)
  familia_dominante <- vapply(seq_len(n), function(i) {
    vals <- clases_familia[i, ]
    vals <- vals[!is.na(vals)]
    if (length(vals) == 0) return(NA_character_)
    if (n_benign[i] == n_malignant[i]) return("empate_visual")
    if (n_malignant[i] > n_benign[i]) "malignant" else "benign"
  }, character(1))

  acuerdo <- vapply(seq_len(n), function(i) {
    vals <- clases_familia[i, ]
    vals <- vals[!is.na(vals)]
    if (length(vals) == 0) return(NA_real_)
    mean(vals == clase_predicha[i])
  }, numeric(1))
  conflicto <- 1 - acuerdo
  tipo_conflicto <- ifelse(
    is.na(acuerdo), "sin_representaciones",
    ifelse(acuerdo >= 0.80, "coherencia_alta",
           ifelse(acuerdo >= 0.60, "coherencia_media", "conflicto_visual_alto"))
  )

  salida$coherencia_benign <- score_benign
  salida$coherencia_malignant <- score_malignant
  salida$clase_predicha <- clase_predicha
  salida$prob_max <- prob_max
  salida$margen <- margen
  salida$acuerdo_representaciones <- acuerdo
  salida$conflicto_visual <- conflicto
  salida$familias_a_favor_benign <- familias_a_favor_benign
  salida$familias_a_favor_malignant <- familias_a_favor_malignant
  salida$balance_votos_visuales <- balance_votos
  salida$familia_dominante <- familia_dominante
  salida$tipo_conflicto_visual <- tipo_conflicto
  salida$n_representaciones <- length(pred_familias)
  salida
}

#' Aplicar politica adaptativa por coherencia visual
#'
#' Integra probabilidad, margen y acuerdo entre representaciones para separar
#' decision aceptada y frontera de revision.
#'
#' @param predicciones Data frame producido por `predecir_coherencia_visual_ds()`.
#' @param umbral_prob Umbral minimo de coherencia dominante.
#' @param umbral_margen Umbral minimo de separacion entre coherencias.
#' @param umbral_acuerdo Umbral minimo de acuerdo entre familias visuales.
#' @return Data frame con zona y motivo de decision.
#' @export
aplicar_politica_coherencia_visual <- function(predicciones,
                                               umbral_prob = 0.55,
                                               umbral_margen = 0.10,
                                               umbral_acuerdo = 0.60) {
  validar_columnas(predicciones, c("prob_max", "margen", "acuerdo_representaciones"), "predicciones")
  salida <- predicciones
  ok_prob <- salida$prob_max >= umbral_prob
  ok_margen <- salida$margen >= umbral_margen
  ok_acuerdo <- salida$acuerdo_representaciones >= umbral_acuerdo

  salida$zona_decision <- ifelse(ok_prob & ok_margen & ok_acuerdo, "decision_aceptada", "frontera_revision")
  salida$motivo_decision <- ifelse(
    ok_prob & ok_margen & ok_acuerdo,
    "coherencia_margen_y_acuerdo_suficientes",
    ifelse(!ok_acuerdo, "conflicto_entre_representaciones",
           ifelse(!ok_prob & !ok_margen, "baja_coherencia_y_bajo_margen",
                  ifelse(!ok_prob, "baja_coherencia", "bajo_margen_coherencia")))
  )
  salida$umbral_prob <- umbral_prob
  salida$umbral_margen <- umbral_margen
  salida$umbral_acuerdo <- umbral_acuerdo
  salida
}

#' Evaluar representaciones visuales parciales
#'
#' Calcula metricas binarias por cada familia visual del modelo de coherencia.
#'
#' @param predicciones_coherencia Data frame producido por `predecir_coherencia_visual_ds()`.
#' @return Data frame con metricas por familia.
#' @export
evaluar_representaciones_visual_ds <- function(predicciones_coherencia) {
  validar_columnas(predicciones_coherencia, "clase_real", "predicciones_coherencia")
  cols_clase <- grep("^clase_", names(predicciones_coherencia), value = TRUE)
  cols_clase <- setdiff(cols_clase, c("clase_real", "clase_predicha"))
  if (length(cols_clase) == 0) return(data.frame())

  salida <- do.call(rbind, lapply(cols_clase, function(col) {
    tmp <- data.frame(
      clase_real = predicciones_coherencia$clase_real,
      clase_predicha = predicciones_coherencia[[col]],
      stringsAsFactors = FALSE
    )
    met <- calcular_metricas_binarias(tmp)$global
    data.frame(
      familia_visual = sub("^clase_", "", col),
      n = met$n,
      accuracy = met$accuracy,
      macro_f1 = met$macro_f1,
      balanced_accuracy = met$balanced_accuracy,
      stringsAsFactors = FALSE
    )
  }))
  rownames(salida) <- NULL
  salida
}

#' Construir matriz explicativa de coherencia visual
#'
#' Resume el comportamiento de las familias visuales y su aporte a la decision.
#'
#' @param modelo Modelo de coherencia visual.
#' @param metricas_familias Data frame opcional de metricas por familia.
#' @return Data frame explicativo de la matriz de coherencia visual.
#' @export
construir_matriz_coherencia_multirrepresentacional <- function(modelo,
                                                               metricas_familias = NULL) {
  if (!inherits(modelo, "modelo_coherencia_visual_ds")) {
    stop("modelo debe provenir de entrenar_coherencia_visual_ds().", call. = FALSE)
  }
  base <- modelo$resumen_familias
  if (nrow(base) == 0) return(base)
  base$concepto_visual <- base$familia_visual
  base$sentido_visual_esperado <- c(
    color = "Diferencias cromaticas globales y saturacion",
    forma = "Distribucion espacial, asimetria y masa visual por bloques",
    borde = "Transicion periferica aproximada y cambios alrededor de la lesion",
    textura = "Variabilidad local y heterogeneidad de intensidad/color",
    contraste = "Diferencias de brillo, rango y separacion tonal"
  )[base$familia_visual]
  base$sentido_visual_esperado[is.na(base$sentido_visual_esperado)] <- "Evidencia visual parcial comparable"
  base$peso_integracion <- as.numeric(modelo$pesos[base$familia_visual])
  base$metodo_pesos <- if (!is.null(modelo$metodo_pesos)) modelo$metodo_pesos else "no_registrado"
  base$coherencia_visual <- "por_evaluar"
  base$decision_rasgo <- "mantener_en_observacion"

  if (!is.null(metricas_familias) && nrow(metricas_familias) > 0) {
    base <- merge(base, metricas_familias, by = "familia_visual", all.x = TRUE, sort = FALSE)
    base$coherencia_visual <- ifelse(
      is.na(base$macro_f1), "por_evaluar",
      ifelse(base$macro_f1 >= 0.80, "fuerte",
             ifelse(base$macro_f1 >= 0.70, "moderada",
                    ifelse(base$macro_f1 >= 0.60, "debil", "revision")))
    )
    base$decision_rasgo <- ifelse(
      base$coherencia_visual %in% c("fuerte", "moderada"), "mantener",
      ifelse(base$coherencia_visual == "debil", "combinar_o_revisar", "revisar")
    )
  }

  base
}

#' Calcular pesos controlados DSNeuralRNAS por coherencia visual esperada
#'
#' Combina el desempeno interno de cada familia visual con un prior metodologico
#' de coherencia visual. Esta funcion mantiene el enfoque DSNeuralRNAS: no agrega
#' clasificadores externos, sino que regula la integracion de evidencias para que
#' familias con baja estabilidad conceptual, como contraste aislado, no dominen la
#' decision final.
#'
#' @param metricas_familias Data frame con metricas por familia visual.
#' @param metodo Indicador base para ponderar.
#' @param prior_familias Vector nombrado con pesos previos por familia visual.
#' @param potencia Potencia aplicada al indicador de desempeno.
#' @param potencia_prior Potencia aplicada al prior visual.
#' @param peso_min Peso minimo relativo antes de normalizar.
#' @return Vector numerico nombrado con pesos normalizados.
#' @export
calcular_pesos_familias_visual_ds_controlado <- function(metricas_familias,
                                                         metodo = "macro_f1",
                                                         prior_familias = c(
                                                           color = 0.18,
                                                           forma = 0.22,
                                                           borde = 0.24,
                                                           textura = 0.22,
                                                           contraste = 0.14
                                                         ),
                                                         potencia = 2,
                                                         potencia_prior = 1,
                                                         peso_min = 0.05) {
  if (!is.data.frame(metricas_familias) || nrow(metricas_familias) == 0) {
    return(numeric())
  }
  validar_columnas(metricas_familias, "familia_visual", "metricas_familias")

  if (!metodo %in% names(metricas_familias)) {
    metodo <- intersect(c("macro_f1", "balanced_accuracy", "accuracy"), names(metricas_familias))[1]
  }
  if (is.na(metodo) || length(metodo) == 0) {
    stop("metricas_familias no contiene indicadores para calcular pesos.", call. = FALSE)
  }

  valores <- as.numeric(metricas_familias[[metodo]])
  valores[is.na(valores) | !is.finite(valores)] <- 0
  valores <- pmax(valores, peso_min)

  familias <- as.character(metricas_familias$familia_visual)
  prior <- as.numeric(prior_familias[familias])
  prior[is.na(prior) | !is.finite(prior)] <- median(as.numeric(prior_familias), na.rm = TRUE)
  prior[is.na(prior) | prior <= 0] <- peso_min

  valores <- (valores ^ potencia) * (prior ^ potencia_prior)
  if (sum(valores) <= 0) valores <- rep(1, length(valores))
  pesos <- valores / sum(valores)
  names(pesos) <- familias
  pesos
}

#' Aplicar politica adaptativa controlada por conflicto visual
#'
#' Extiende la politica de coherencia visual agregando control de votos,
#' conflicto visual alto y empate entre representaciones. La finalidad es reducir
#' decisiones aceptadas cuando la matriz de coherencia muestra evidencia dividida.
#'
#' @param predicciones Data frame producido por `predecir_coherencia_visual_ds()`.
#' @param umbral_prob Umbral minimo de coherencia dominante.
#' @param umbral_margen Umbral minimo de separacion entre coherencias.
#' @param umbral_acuerdo Umbral minimo de acuerdo entre familias visuales.
#' @param balance_minimo Minima diferencia de votos visuales para aceptar sin conflicto.
#' @return Data frame con zona y motivo de decision.
#' @export
aplicar_politica_coherencia_visual_controlada <- function(predicciones,
                                                          umbral_prob = 0.55,
                                                          umbral_margen = 0.10,
                                                          umbral_acuerdo = 0.60,
                                                          balance_minimo = 2) {
  salida <- aplicar_politica_coherencia_visual(
    predicciones,
    umbral_prob = umbral_prob,
    umbral_margen = umbral_margen,
    umbral_acuerdo = umbral_acuerdo
  )

  validar_columnas(salida, c("balance_votos_visuales", "tipo_conflicto_visual", "familia_dominante"), "predicciones")

  empate <- salida$familia_dominante == "empate_visual"
  conflicto_alto <- salida$tipo_conflicto_visual == "conflicto_visual_alto"
  balance_debil <- salida$balance_votos_visuales < balance_minimo

  enviar_frontera <- empate | conflicto_alto | (balance_debil & salida$margen < (umbral_margen * 1.5))
  salida$zona_decision <- ifelse(enviar_frontera, "frontera_revision", salida$zona_decision)
  salida$motivo_decision <- ifelse(
    empate,
    "empate_visual_entre_representaciones",
    ifelse(
      conflicto_alto,
      "conflicto_visual_alto",
      ifelse(
        balance_debil & salida$margen < (umbral_margen * 1.5),
        "balance_visual_debil_con_margen_sensible",
        salida$motivo_decision
      )
    )
  )
  salida$politica_visual <- "controlada_por_conflicto_visual"
  salida$balance_minimo <- balance_minimo
  salida
}
