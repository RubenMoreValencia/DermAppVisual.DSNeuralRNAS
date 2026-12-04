#' Predecir con modelo visual de centroides de forma robusta
#'
#' Version robusta para prediccion individual en App Shiny. Corrige el caso
#' de una sola imagen, donde `sapply()` puede simplificar las distancias y
#' producir vectores de longitud distinta al construir el data frame de salida.
#' Mantiene la misma logica DSNeuralRNAS de distancia a centroides y
#' probabilidad aproximada por distancia inversa.
#'
#' @param modelo Objeto creado por `entrenar_centroides_visual()`.
#' @param matriz_visual Data frame con rasgos visuales.
#' @return Data frame con prediccion, probabilidad, margen y distancias.
#' @export
predecir_centroides_visual <- function(modelo, matriz_visual) {
  if (!inherits(modelo, "modelo_centroides_visual")) {
    stop("modelo debe provenir de entrenar_centroides_visual().", call. = FALSE)
  }
  if (!is.data.frame(matriz_visual)) {
    stop("matriz_visual debe ser un data.frame.", call. = FALSE)
  }

  rasgos <- modelo$rasgos
  validar_columnas(matriz_visual, rasgos, "matriz_visual")

  n <- nrow(matriz_visual)
  if (n == 0) {
    stop("matriz_visual no contiene filas para predecir.", call. = FALSE)
  }

  datos <- matriz_visual[, rasgos, drop = FALSE]
  datos <- aplicar_normalizacion_aprendida(datos, modelo$centros, modelo$escalas)

  clases <- as.character(modelo$clases)
  if (length(clases) == 0) {
    stop("El modelo no contiene clases entrenadas.", call. = FALSE)
  }

  # Construccion matricial explicita para evitar simplificacion en n = 1.
  distancias <- matrix(
    NA_real_,
    nrow = n,
    ncol = length(clases),
    dimnames = list(NULL, clases)
  )

  datos_mat <- as.matrix(datos[, rasgos, drop = FALSE])
  for (cl in clases) {
    centro <- as.numeric(modelo$centroides[cl, rasgos, drop = TRUE])
    diferencia <- sweep(datos_mat, 2, centro, "-")
    distancias[, cl] <- sqrt(rowSums(diferencia^2, na.rm = TRUE))
  }

  scores <- 1 / (distancias + 1e-8)
  suma_scores <- rowSums(scores)
  suma_scores[is.na(suma_scores) | suma_scores == 0] <- 1
  probs <- scores / suma_scores

  clase_predicha <- colnames(probs)[max.col(probs, ties.method = "first")]
  prob_max <- apply(probs, 1, max)

  if (ncol(probs) >= 2) {
    prob_orden <- t(apply(probs, 1, sort, decreasing = TRUE))
    margen <- prob_orden[, 1] - prob_orden[, 2]
  } else {
    margen <- as.numeric(probs[, 1])
  }

  id_imagen <- if ("id_imagen" %in% names(matriz_visual)) {
    as.character(matriz_visual$id_imagen)
  } else {
    as.character(seq_len(n))
  }

  clase_real <- if (modelo$clase_col %in% names(matriz_visual)) {
    as.character(matriz_visual[[modelo$clase_col]])
  } else {
    rep(NA_character_, n)
  }

  salida <- data.frame(
    id_imagen = id_imagen,
    clase_real = clase_real,
    clase_predicha = as.character(clase_predicha),
    prob_max = as.numeric(prob_max),
    margen = as.numeric(margen),
    stringsAsFactors = FALSE
  )

  for (cl in clases) {
    salida[[paste0("prob_", cl)]] <- as.numeric(probs[, cl])
    salida[[paste0("dist_", cl)]] <- as.numeric(distancias[, cl])
  }

  salida
}
