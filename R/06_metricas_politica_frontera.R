#' Calcular métricas binarias
#'
#' Calcula accuracy, macro-F1, balanced accuracy y métricas por clase.
#'
#' @param predicciones Data frame con clase real y predicha.
#' @param real_col Columna de clase real.
#' @param pred_col Columna de clase predicha.
#' @return Lista con métricas globales, métricas por clase y matriz de confusión.
#' @export
calcular_metricas_binarias <- function(predicciones,
                                       real_col = "clase_real",
                                       pred_col = "clase_predicha") {
  validar_columnas(predicciones, c(real_col, pred_col), "predicciones")
  datos <- predicciones[predicciones[[real_col]] %in% c("benign", "malignant") &
                         predicciones[[pred_col]] %in% c("benign", "malignant"), , drop = FALSE]
  clases <- c("benign", "malignant")
  if (nrow(datos) == 0) stop("No hay predicciones binarias evaluables.", call. = FALSE)
  cm <- table(
    real = factor(datos[[real_col]], levels = clases),
    pred = factor(datos[[pred_col]], levels = clases)
  )

  por_clase <- do.call(rbind, lapply(clases, function(cl) {
    tp <- cm[cl, cl]
    fp <- sum(cm[, cl]) - tp
    fn <- sum(cm[cl, ]) - tp
    tn <- sum(cm) - tp - fp - fn
    precision <- ifelse(tp + fp == 0, NA, tp / (tp + fp))
    recall <- ifelse(tp + fn == 0, NA, tp / (tp + fn))
    especificidad <- ifelse(tn + fp == 0, NA, tn / (tn + fp))
    f1 <- ifelse(is.na(precision + recall) || precision + recall == 0, NA, 2 * precision * recall / (precision + recall))
    data.frame(clase = cl, precision = precision, recall = recall, especificidad = especificidad, f1 = f1)
  }))

  accuracy <- sum(diag(cm)) / sum(cm)
  macro_f1 <- mean(por_clase$f1, na.rm = TRUE)
  balanced_accuracy <- mean(por_clase$recall, na.rm = TRUE)

  list(
    global = data.frame(
      n = nrow(datos),
      accuracy = accuracy,
      macro_f1 = macro_f1,
      balanced_accuracy = balanced_accuracy
    ),
    por_clase = por_clase,
    matriz_confusion = as.data.frame.matrix(cm)
  )
}

#' Aplicar política adaptativa visual
#'
#' Clasifica cada predicción como decisión aceptada o frontera de revisión
#' según probabilidad máxima y margen entre clases.
#'
#' @param predicciones Data frame con `prob_max` y `margen`.
#' @param umbral_prob Umbral mínimo de confianza.
#' @param umbral_margen Umbral mínimo de separación.
#' @return Data frame con zona de decisión y motivo.
#' @details
#' Esta función no emite diagnóstico clínico. Solo organiza una decisión
#' computacional exploratoria para revisión metodológica.
#' @export
aplicar_politica_adaptativa_visual <- function(predicciones,
                                               umbral_prob = 0.30,
                                               umbral_margen = 0.35) {
  validar_columnas(predicciones, c("prob_max", "margen"), "predicciones")
  salida <- predicciones
  ok_prob <- salida$prob_max >= umbral_prob
  ok_margen <- salida$margen >= umbral_margen

  salida$zona_decision <- ifelse(ok_prob & ok_margen, "decision_aceptada", "frontera_revision")
  salida$motivo_decision <- ifelse(ok_prob & ok_margen, "probabilidad_y_margen_suficientes",
                            ifelse(!ok_prob & !ok_margen, "baja_confianza_y_bajo_margen",
                            ifelse(!ok_prob, "baja_confianza", "bajo_margen")))
  salida$umbral_prob <- umbral_prob
  salida$umbral_margen <- umbral_margen
  salida
}

#' Detectar frontera de revisión visual
#'
#' Resume y etiqueta casos en frontera de revisión.
#'
#' @param decisiones Data frame resultante de `aplicar_politica_adaptativa_visual()`.
#' @return Data frame con casos en frontera.
#' @export
detectar_frontera_revision_visual <- function(decisiones) {
  validar_columnas(decisiones, c("zona_decision", "motivo_decision"), "decisiones")
  frontera <- decisiones[decisiones$zona_decision == "frontera_revision", , drop = FALSE]
  if (nrow(frontera) == 0) return(frontera)
  frontera$tipo_frontera <- frontera$motivo_decision
  frontera$prioridad_revision <- ifelse(frontera$motivo_decision == "baja_confianza_y_bajo_margen", "alta", "media")
  frontera
}
