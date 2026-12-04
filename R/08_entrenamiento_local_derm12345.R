#' Crear tabla local desde carpetas DERM12345
#'
#' Recorre una carpeta local con subcarpetas `derm12345_test`,
#' `derm12345_train_part_1` y `derm12345_train_part_2`. Dentro de cada una
#' espera carpetas por subclase, tal como se organiza DERM12345.
#'
#' @param ruta_base Carpeta local que contiene las carpetas train/test de DERM12345.
#' @param extensiones Extensiones de imagen aceptadas.
#' @return Data frame con rutas, split, subclase, etiqueta y clase binaria.
#' @details
#' Esta funcion no descarga datos ni modifica imagenes. Solo organiza una tabla
#' local para experimentacion computacional exploratoria. La clase binaria se
#' deriva de la taxonomia publicada de DERM12345 y debe usarse con alcance no
#' clinico.
#' @export
crear_metadata_local_derm12345 <- function(ruta_base,
                                           extensiones = c("jpg", "jpeg", "png")) {
  if (!dir.exists(ruta_base)) {
    stop("No existe ruta_base: ", ruta_base, call. = FALSE)
  }

  carpetas <- c("derm12345_train_part_1", "derm12345_train_part_2", "derm12345_test")
  rutas_carpetas <- file.path(ruta_base, carpetas)
  existentes <- rutas_carpetas[dir.exists(rutas_carpetas)]

  if (length(existentes) == 0) {
    stop("No se encontraron carpetas derm12345_train_part_1, derm12345_train_part_2 o derm12345_test en: ", ruta_base,
         call. = FALSE)
  }

  patron <- paste0("\\.(", paste(extensiones, collapse = "|"), ")$")
  registros <- list()

  for (carpeta in existentes) {
    archivos <- list.files(carpeta, pattern = patron, recursive = TRUE,
                           full.names = TRUE, ignore.case = TRUE)
    if (length(archivos) == 0) next

    nombre_carpeta <- basename(carpeta)
    split <- ifelse(grepl("test", nombre_carpeta, ignore.case = TRUE), "test", "train")
    rel <- substring(archivos, nchar(carpeta) + 2)
    subclase <- vapply(strsplit(rel, .Platform$file.sep, fixed = TRUE), `[`, character(1), 1)

    registros[[length(registros) + 1]] <- data.frame(
      id_imagen = tools::file_path_sans_ext(basename(archivos)),
      archivo = basename(archivos),
      ruta = archivos,
      carpeta_origen = nombre_carpeta,
      split = split,
      subclase = subclase,
      label = subclase,
      stringsAsFactors = FALSE
    )
  }

  salida <- do.call(rbind, registros)
  if (is.null(salida) || nrow(salida) == 0) {
    stop("No se encontraron imagenes con extensiones: ", paste(extensiones, collapse = ", "), call. = FALSE)
  }

  salida <- mapear_subclases_derm12345(salida)
  salida <- salida[!is.na(salida$clase_binaria), , drop = FALSE]
  rownames(salida) <- NULL
  salida
}

#' Tabla taxonomica computacional de subclases DERM12345
#'
#' Devuelve una tabla interna con subclase, grupo computacional y clase binaria
#' derivada de la taxonomia DERM12345.
#'
#' @return Data frame con 40 subclases.
#' @export
tabla_taxonomia_derm12345 <- function() {
  data.frame(
    label = c(
      "acb", "ccb", "mcb", "cb", "bdb", "db", "ajb", "cjb", "jb",
      "isl", "ls", "sl", "acd", "ccd", "cd", "ajd", "srjd", "jd", "rd",
      "alm", "anm", "lm", "lmm", "mel", "sk", "lk", "df", "angk", "ha", "la", "pg", "sa",
      "ak", "bcc", "bd", "ch", "mpd", "scc", "dfsp", "ks"
    ),
    subclase_nombre = c(
      "Acral Compound Banal", "Congenital Compound Banal", "Miescher Compound Banal", "Compound Nevus Banal",
      "Blue Dermal Banal", "Dermal Nevus Banal", "Acral Junctional Banal", "Congenital Junctional Banal",
      "Junctional Nevus Banal", "Ink Spot Lentigo", "Lentigo Simplex", "Solar Lentigo",
      "Acral Compound Dysplastic", "Congenital Compound Dysplastic", "Compound Nevus Dysplastic",
      "Acral Junctional Dysplastic", "Spitz/Reed Junctional Dysplastic", "Junctional Nevus Dysplastic",
      "Recurrent Dysplastic", "Acral Lentiginous Melanoma", "Acral Nodular Melanoma", "Lentigo Maligna",
      "Lentigo Maligna Melanoma", "Melanoma", "Seborrheic Keratosis", "Lichenoid Keratosis",
      "Dermatofibroma", "Angiokeratoma", "Hemangioma", "Lymphangioma", "Pyogenic Granuloma", "Spider Angioma",
      "Actinic Keratosis", "Basal Cell Carcinoma", "Bowen Disease", "Cutaneous Horn", "Mammary Paget Disease",
      "Squamous Cell Carcinoma", "Dermatofibrosarcoma Protuberans", "Kaposi Sarcoma"
    ),
    superclase_derm = c(
      rep("Melanocytic Benign", 19), rep("Melanocytic Malignant", 5),
      rep("Nonmelanocytic Benign", 8), "Nonmelanocytic Indeterminate",
      rep("Nonmelanocytic Malignant", 7)
    ),
    clase_binaria = c(
      rep("benign", 19), rep("malignant", 5), rep("benign", 8),
      "indeterminate", rep("malignant", 7)
    ),
    stringsAsFactors = FALSE
  )
}

#' Mapear subclases locales DERM12345
#'
#' Agrega columnas taxonomicas a una tabla local usando el nombre de carpeta o
#' etiqueta de subclase.
#'
#' @param datos Data frame con columna `subclase` o `label`.
#' @return Data frame con columnas taxonomicas y clase binaria.
#' @export
mapear_subclases_derm12345 <- function(datos) {
  if (!is.data.frame(datos)) stop("datos debe ser un data.frame.", call. = FALSE)
  columna <- if ("subclase" %in% names(datos)) "subclase" else if ("label" %in% names(datos)) "label" else NA_character_
  if (is.na(columna)) stop("datos debe contener columna subclase o label.", call. = FALSE)

  tax <- tabla_taxonomia_derm12345()
  clave_tax <- normalizar_clave_subclase(tax$label)
  clave_datos <- normalizar_clave_subclase(datos[[columna]])
  idx <- match(clave_datos, clave_tax)

  salida <- datos
  salida$label_taxonomia <- tax$label[idx]
  salida$subclase_nombre <- tax$subclase_nombre[idx]
  salida$superclase_derm <- tax$superclase_derm[idx]
  salida$clase_binaria <- tax$clase_binaria[idx]
  salida
}

#' Normalizar clave de subclase DERM12345
#'
#' @param x Vector de texto.
#' @return Vector normalizado para emparejar carpetas locales con etiquetas.
#' @keywords internal
normalizar_clave_subclase <- function(x) {
  x <- normalizar_texto_ds(x)
  x <- gsub("[^a-z0-9]+", "_", x)
  x <- gsub("^_|_$", "", x)

  alias <- c(
    "basal_cell_carcinoma" = "bcc",
    "bowens_disease" = "bd",
    "bowen_disease" = "bd",
    "cutaneous_horn" = "ch",
    "mammary_paget_disease" = "mpd",
    "squamous_cell_carcinoma" = "scc",
    "dermatofibrosarcoma_protuberans" = "dfsp",
    "kaposi_sarcoma" = "ks",
    "actinic_keratosis" = "ak",
    "seborrheic_keratosis" = "sk",
    "lichenoid_keratosis" = "lk",
    "dermatofibroma" = "df",
    "angiokeratoma" = "angk",
    "hemangioma" = "ha",
    "lymphangioma" = "la",
    "pyogenic_granuloma" = "pg",
    "spider_angioma" = "sa",
    "melanoma" = "mel",
    "acral_lentiginous_melanoma" = "alm",
    "acral_nodular_melanoma" = "anm",
    "lentigo_maligna" = "lm",
    "lentigo_maligna_melanoma" = "lmm",
    "ink_spot_lentigo" = "isl",
    "lentigo_simplex" = "ls",
    "solar_lentigo" = "sl"
  )

  reemplazar <- x %in% names(alias)
  x[reemplazar] <- unname(alias[x[reemplazar]])
  x
}

#' Reducir muestra local para prueba rapida
#'
#' Permite ejecutar una verificacion funcional sin procesar todas las imagenes.
#'
#' @param metadata Data frame local.
#' @param n_por_clase_binaria Numero maximo por clase binaria y split.
#' @param semilla Semilla reproducible.
#' @return Data frame reducido.
#' @export
reducir_muestra_local_derm12345 <- function(metadata,
                                            n_por_clase_binaria = 80,
                                            semilla = 123) {
  validar_columnas(metadata, c("split", "clase_binaria"), "metadata")
  set.seed(semilla)
  partes <- split(metadata, paste(metadata$split, metadata$clase_binaria, sep = "__"))
  salida <- do.call(rbind, lapply(partes, function(d) {
    if (nrow(d) <= n_por_clase_binaria) return(d)
    d[sample(seq_len(nrow(d)), n_por_clase_binaria), , drop = FALSE]
  }))
  rownames(salida) <- NULL
  salida
}

#' Entrenar modelo local DERM12345 desde carpetas
#'
#' Ejecuta el flujo base con imagenes locales: metadata, matriz visual,
#' coherencia, entrenamiento por centroides, evaluacion, politica adaptativa,
#' frontera y trazabilidad.
#'
#' @param ruta_base Carpeta local con carpetas DERM12345.
#' @param salida_dir Carpeta de salidas.
#' @param modo_rapido Si `TRUE`, reduce la muestra para validar funcionalidad.
#' @param n_por_clase_rapido Maximo por clase y split cuando `modo_rapido = TRUE`.
#' @param grilla_bloques Grilla para rasgos por bloques.
#' @param tamano_trabajo Tamaño opcional de trabajo en memoria antes de extraer rasgos. Por defecto 128.
#' @param umbral_prob Umbral de probabilidad para politica adaptativa.
#' @param umbral_margen Umbral de margen para politica adaptativa.
#' @param semilla Semilla reproducible.
#' @return Lista con objetos centrales del entrenamiento.
#' @export
entrenar_derm12345_local <- function(ruta_base,
                                     salida_dir = "outputs",
                                     modo_rapido = TRUE,
                                     n_por_clase_rapido = 80,
                                     grilla_bloques = 4,
                                     tamano_trabajo = 128,
                                     umbral_prob = 0.55,
                                     umbral_margen = 0.10,
                                     semilla = 123) {
  crear_directorios_salida(salida_dir)

  mensaje <- function(...) message(format(Sys.time(), "%H:%M:%S"), " | ", ...)
  mensaje("Leyendo estructura local DERM12345...")
  metadata <- crear_metadata_local_derm12345(ruta_base)

  if (modo_rapido) {
    mensaje("Modo rapido activo: reduciendo muestra a ", n_por_clase_rapido, " por split y clase binaria.")
    metadata <- reducir_muestra_local_derm12345(
      metadata,
      n_por_clase_binaria = n_por_clase_rapido,
      semilla = semilla
    )
  }

  metadata_bin <- metadata[metadata$clase_binaria %in% c("benign", "malignant"), , drop = FALSE]
  if (nrow(metadata_bin) == 0) stop("No hay imagenes benign/malignant despues del mapeo.", call. = FALSE)

  utils::write.csv(metadata, file.path(salida_dir, "matrices", "metadata_local_derm12345.csv"), row.names = FALSE)
  mensaje("Imagenes disponibles: ", nrow(metadata), "; binarias: ", nrow(metadata_bin))
  mensaje("Distribucion binaria:")
  print(table(metadata_bin$split, metadata_bin$clase_binaria))

  train <- metadata_bin[metadata_bin$split == "train", , drop = FALSE]
  test <- metadata_bin[metadata_bin$split == "test", , drop = FALSE]
  if (nrow(train) == 0 || nrow(test) == 0) {
    stop("Se requieren imagenes en split train y test.", call. = FALSE)
  }

  mensaje("Construyendo matriz visual train...")
  matriz_train <- construir_matriz_visual(
    train,
    grilla_bloques = grilla_bloques,
    continuar_con_error = TRUE,
    tamano_trabajo = tamano_trabajo,
    conservar_aspecto = TRUE,
    mostrar_progreso = TRUE,
    nombre_etapa = "matriz visual train"
  )
  mensaje("Construyendo matriz visual test...")
  matriz_test <- construir_matriz_visual(
    test,
    grilla_bloques = grilla_bloques,
    continuar_con_error = TRUE,
    tamano_trabajo = tamano_trabajo,
    conservar_aspecto = TRUE,
    mostrar_progreso = TRUE,
    nombre_etapa = "matriz visual test"
  )

  matriz_train <- limpiar_matriz_visual_entrenable(matriz_train)
  matriz_test <- limpiar_matriz_visual_entrenable(matriz_test)

  utils::write.csv(matriz_train, file.path(salida_dir, "matrices", "matriz_visual_train_local.csv"), row.names = FALSE)
  utils::write.csv(matriz_test, file.path(salida_dir, "matrices", "matriz_visual_test_local.csv"), row.names = FALSE)

  mensaje("Construyendo coherencia visual inicial...")
  coherencia <- construir_coherencia_visual(matriz_train)
  utils::write.csv(coherencia, file.path(salida_dir, "matrices", "matriz_coherencia_visual_local.csv"), row.names = FALSE)

  rasgos_mantener <- coherencia$rasgo_computacional[coherencia$decision_rasgo %in% c("mantener", "combinar")]
  if (length(rasgos_mantener) < 5) rasgos_mantener <- columnas_rasgos_numericos(matriz_train)

  mensaje("Entrenando modelo de centroides visuales con ", length(rasgos_mantener), " rasgos...")
  modelo <- entrenar_centroides_visual(matriz_train, rasgos = rasgos_mantener)
  saveRDS(modelo, file.path(salida_dir, "modelos", "modelo_centroides_derm12345_local.rds"))

  pred_train <- predecir_centroides_visual(modelo, matriz_train)
  pred_test <- predecir_centroides_visual(modelo, matriz_test)

  met_train <- calcular_metricas_binarias(pred_train)
  met_test <- calcular_metricas_binarias(pred_test)

  utils::write.csv(pred_train, file.path(salida_dir, "metricas", "predicciones_train_local.csv"), row.names = FALSE)
  utils::write.csv(pred_test, file.path(salida_dir, "metricas", "predicciones_test_local.csv"), row.names = FALSE)
  utils::write.csv(met_train$global, file.path(salida_dir, "metricas", "metricas_globales_train_local.csv"), row.names = FALSE)
  utils::write.csv(met_test$global, file.path(salida_dir, "metricas", "metricas_globales_test_local.csv"), row.names = FALSE)
  utils::write.csv(met_train$por_clase, file.path(salida_dir, "metricas", "metricas_por_clase_train_local.csv"), row.names = FALSE)
  utils::write.csv(met_test$por_clase, file.path(salida_dir, "metricas", "metricas_por_clase_test_local.csv"), row.names = FALSE)
  utils::write.csv(met_test$matriz_confusion, file.path(salida_dir, "metricas", "matriz_confusion_test_local.csv"), row.names = TRUE)

  decision_test <- aplicar_politica_adaptativa_visual(pred_test, umbral_prob = umbral_prob, umbral_margen = umbral_margen)
  frontera_test <- detectar_frontera_revision_visual(decision_test)
  utils::write.csv(decision_test, file.path(salida_dir, "frontera", "politica_adaptativa_test_local.csv"), row.names = FALSE)
  utils::write.csv(frontera_test, file.path(salida_dir, "frontera", "casos_frontera_test_local.csv"), row.names = FALSE)

  trazabilidad <- construir_trazabilidad_adtr_visual(decision_test, matriz_test)
  utils::write.csv(trazabilidad, file.path(salida_dir, "adtr", "trazabilidad_adtr_test_local.csv"), row.names = FALSE)

  reporte <- generar_reporte_local_derm12345(
    metadata = metadata,
    met_train = met_train,
    met_test = met_test,
    decision_test = decision_test,
    frontera_test = frontera_test,
    modo_rapido = modo_rapido,
    ruta_base = ruta_base,
    salida_dir = salida_dir
  )

  mensaje("Entrenamiento local finalizado.")
  mensaje("Modelo: ", file.path(salida_dir, "modelos", "modelo_centroides_derm12345_local.rds"))
  mensaje("Reporte: ", reporte)
  mensaje("Metricas test:")
  print(met_test$global)
  mensaje("Metricas por clase test:")
  print(met_test$por_clase)
  mensaje("Zonas de decision test:")
  print(table(decision_test$zona_decision))

  invisible(list(
    metadata = metadata,
    matriz_train = matriz_train,
    matriz_test = matriz_test,
    coherencia = coherencia,
    modelo = modelo,
    pred_train = pred_train,
    pred_test = pred_test,
    metricas_train = met_train,
    metricas_test = met_test,
    decision_test = decision_test,
    frontera_test = frontera_test,
    trazabilidad = trazabilidad,
    reporte = reporte
  ))
}

#' Limpiar matriz visual para entrenamiento
#'
#' @param matriz Data frame de matriz visual.
#' @return Matriz sin filas con error de lectura y con rasgos numericos validos.
#' @keywords internal
limpiar_matriz_visual_entrenable <- function(matriz) {
  if ("error_lectura" %in% names(matriz)) {
    matriz <- matriz[is.na(matriz$error_lectura) | matriz$error_lectura == "", , drop = FALSE]
  }
  rasgos <- columnas_rasgos_numericos(matriz)
  for (r in rasgos) {
    matriz[[r]][!is.finite(matriz[[r]])] <- 0
    matriz[[r]][is.na(matriz[[r]])] <- 0
  }
  matriz
}

#' Generar reporte local DERM12345
#'
#' @param metadata Metadata usada.
#' @param met_train Metricas train.
#' @param met_test Metricas test.
#' @param decision_test Decisiones test.
#' @param frontera_test Casos frontera.
#' @param modo_rapido Indicador de modo rapido.
#' @param ruta_base Ruta base local.
#' @param salida_dir Carpeta de salida.
#' @return Ruta del reporte.
#' @keywords internal
generar_reporte_local_derm12345 <- function(metadata,
                                            met_train,
                                            met_test,
                                            decision_test,
                                            frontera_test,
                                            modo_rapido,
                                            ruta_base,
                                            salida_dir) {
  ruta <- file.path(salida_dir, "reportes", "reporte_entrenamiento_local_derm12345.md")
  txt <- c(
    "# Reporte de entrenamiento local DermAppVisual.DSNeuralRNAS",
    "",
    "## Alcance",
    "Entrenamiento computacional exploratorio sobre imagenes locales DERM12345. No constituye diagnostico clinico.",
    "",
    paste0("- Ruta base local: `", ruta_base, "`"),
    paste0("- Modo rapido: ", modo_rapido),
    paste0("- Total de registros organizados: ", nrow(metadata)),
    "",
    "## Distribucion por split y clase",
    paste(capture.output(print(table(metadata$split, metadata$clase_binaria, useNA = "ifany"))), collapse = "\n"),
    "",
    "## Metricas globales train",
    paste(capture.output(print(met_train$global)), collapse = "\n"),
    "",
    "## Metricas globales test",
    paste(capture.output(print(met_test$global)), collapse = "\n"),
    "",
    "## Metricas por clase test",
    paste(capture.output(print(met_test$por_clase)), collapse = "\n"),
    "",
    "## Frontera de revision",
    paste0("- Decisiones evaluadas en test: ", nrow(decision_test)),
    paste0("- Casos en frontera: ", nrow(frontera_test)),
    "",
    "## Archivos principales",
    "- `outputs/modelos/modelo_centroides_derm12345_local.rds`",
    "- `outputs/matrices/matriz_visual_train_local.csv`",
    "- `outputs/matrices/matriz_visual_test_local.csv`",
    "- `outputs/matrices/matriz_coherencia_visual_local.csv`",
    "- `outputs/metricas/metricas_globales_test_local.csv`",
    "- `outputs/frontera/politica_adaptativa_test_local.csv`",
    "- `outputs/adtr/trazabilidad_adtr_test_local.csv`"
  )
  writeLines(txt, ruta, useBytes = TRUE)
  ruta
}
