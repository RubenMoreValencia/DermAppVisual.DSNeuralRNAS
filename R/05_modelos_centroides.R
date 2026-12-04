#' Entrenar modelo visual de centroides
#'
#' Entrena un clasificador base interpretable usando centroides por clase sobre
#' rasgos visuales normalizados.
#'
#' @param matriz_visual Data frame con rasgos y clase.
#' @param clase_col Columna de clase.
#' @param rasgos Vector opcional de rasgos.
#' @return Lista con centroides, rasgos, centros, escalas y metadatos.
#' @export
entrenar_centroides_visual <- function(matriz_visual,
                                       clase_col = "clase_binaria",
                                       rasgos = NULL) {
  validar_columnas(matriz_visual, clase_col, "matriz_visual")
  datos <- matriz_visual[matriz_visual[[clase_col]] %in% c("benign", "malignant"), , drop = FALSE]
  if (nrow(datos) == 0) stop("No hay datos binarios para entrenar.", call. = FALSE)
  if (is.null(rasgos)) rasgos <- columnas_rasgos_numericos(datos)
  if (length(rasgos) == 0) stop("No hay rasgos numericos para entrenar.", call. = FALSE)

  base_modelo <- datos[, c(clase_col, rasgos), drop = FALSE]
  base_modelo <- base_modelo[stats::complete.cases(base_modelo), , drop = FALSE]
  norm <- normalizar_columnas_numericas(base_modelo, excluir = clase_col)
  centros <- attr(norm, "centros")
  escalas <- attr(norm, "escalas")

  clases <- sort(unique(norm[[clase_col]]))
  centroides <- do.call(rbind, lapply(clases, function(cl) {
    colMeans(norm[norm[[clase_col]] == cl, rasgos, drop = FALSE], na.rm = TRUE)
  }))
  rownames(centroides) <- clases

  estructura <- list(
    tipo = "centroides_visual",
    clase_col = clase_col,
    rasgos = rasgos,
    centroides = centroides,
    centros = centros,
    escalas = escalas,
    clases = clases,
    n_entrenamiento = nrow(norm)
  )
  class(estructura) <- "modelo_centroides_visual"
  estructura
}

#' Predecir con modelo visual de centroides
#'
#' Calcula distancia a centroides, probabilidad aproximada por distancia inversa,
#' margen entre las dos clases más probables y clase predicha.
#'
#' @param modelo Objeto creado por `entrenar_centroides_visual()`.
#' @param matriz_visual Data frame con rasgos visuales.
#' @return Data frame con predicción, probabilidad, margen y distancias.
#' @export
predecir_centroides_visual <- function(modelo, matriz_visual) {
  if (!inherits(modelo, "modelo_centroides_visual")) {
    stop("modelo debe provenir de entrenar_centroides_visual().", call. = FALSE)
  }
  rasgos <- modelo$rasgos
  validar_columnas(matriz_visual, rasgos, "matriz_visual")
  datos <- matriz_visual[, rasgos, drop = FALSE]
  datos <- aplicar_normalizacion_aprendida(datos, modelo$centros, modelo$escalas)

  distancias <- sapply(modelo$clases, function(cl) {
    centro <- modelo$centroides[cl, rasgos]
    sqrt(rowSums((sweep(datos[, rasgos, drop = FALSE], 2, centro, "-"))^2, na.rm = TRUE))
  })
  distancias <- as.matrix(distancias)
  scores <- 1 / (distancias + 1e-8)
  probs <- scores / rowSums(scores)
  clase_predicha <- colnames(probs)[max.col(probs, ties.method = "first")]
  prob_max <- apply(probs, 1, max)
  prob_orden <- t(apply(probs, 1, sort, decreasing = TRUE))
  margen <- if (ncol(prob_orden) >= 2) prob_orden[, 1] - prob_orden[, 2] else prob_orden[, 1]

  salida <- data.frame(
    id_imagen = if ("id_imagen" %in% names(matriz_visual)) matriz_visual$id_imagen else seq_len(nrow(matriz_visual)),
    clase_real = if (modelo$clase_col %in% names(matriz_visual)) matriz_visual[[modelo$clase_col]] else NA_character_,
    clase_predicha = clase_predicha,
    prob_max = as.numeric(prob_max),
    margen = as.numeric(margen),
    stringsAsFactors = FALSE
  )

  for (cl in modelo$clases) {
    salida[[paste0("prob_", cl)]] <- probs[, cl]
    salida[[paste0("dist_", cl)]] <- distancias[, cl]
  }
  salida
}
