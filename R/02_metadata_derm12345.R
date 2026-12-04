#' Preparar metadatos DERM12345
#'
#' Lee o normaliza una tabla de metadatos de DERM12345 y crea nombres estándar
#' para el flujo visual: identificador, paciente, ruta, split, superclase,
#' malignidad, clase principal, subclase y etiqueta.
#'
#' @param metadata Data frame o ruta a un archivo CSV.
#' @param carpeta_imagenes Carpeta base opcional para construir rutas locales.
#' @return Data frame con columnas estándar y columnas originales preservadas.
#' @details
#' La función no descarga datos. Solo organiza metadatos ya disponibles para
#' experimentación reproducible. La taxonomía clínica se conserva como dato de
#' referencia; la interpretación de salida es computacional y exploratoria.
#' @export
preparar_metadata_derm12345 <- function(metadata, carpeta_imagenes = NULL) {
  if (is.character(metadata) && length(metadata) == 1) {
    if (!file.exists(metadata)) stop("No existe el archivo de metadata: ", metadata, call. = FALSE)
    datos <- utils::read.csv(metadata, stringsAsFactors = FALSE, check.names = FALSE)
  } else if (is.data.frame(metadata)) {
    datos <- metadata
  } else {
    stop("metadata debe ser un data.frame o una ruta CSV.", call. = FALSE)
  }

  col_id <- buscar_columna(datos, c("Unique Image ID", "image_id", "id", "isic_id", "filename", "file_name", "image"))
  col_patient <- buscar_columna(datos, c("Patient ID", "patient_id", "patient", "id_patient"))
  col_file <- buscar_columna(datos, c("file_name", "filename", "image", "image_path", "path", "ruta", "Unique Image ID"))
  col_split <- buscar_columna(datos, c("Split", "split", "set", "train_test"))
  col_super <- buscar_columna(datos, c("Super Class", "superclass", "super_class", "super class"))
  col_malig <- buscar_columna(datos, c("Malignancy", "malignancy", "benign_malignant", "malignant"))
  col_main1 <- buscar_columna(datos, c("Main Class 1", "mainclass", "main_class", "main_class_1", "main class 1"))
  col_main2 <- buscar_columna(datos, c("Main Class 2", "main_class_2", "main class 2"))
  col_sub <- buscar_columna(datos, c("Sub Class", "subclass", "sub_class", "sub class"))
  col_label <- buscar_columna(datos, c("Label", "label", "diagnosis", "class", "lesion_class"))

  salida <- datos
  salida$id_imagen <- if (!is.na(col_id)) as.character(datos[[col_id]]) else sprintf("img_%05d", seq_len(nrow(datos)))
  salida$id_paciente <- if (!is.na(col_patient)) as.character(datos[[col_patient]]) else NA_character_
  salida$split <- if (!is.na(col_split)) normalizar_texto_ds(datos[[col_split]]) else NA_character_
  salida$superclase <- if (!is.na(col_super)) as.character(datos[[col_super]]) else NA_character_
  salida$malignidad <- if (!is.na(col_malig)) as.character(datos[[col_malig]]) else NA_character_
  salida$clase_principal_1 <- if (!is.na(col_main1)) as.character(datos[[col_main1]]) else NA_character_
  salida$clase_principal_2 <- if (!is.na(col_main2)) as.character(datos[[col_main2]]) else NA_character_
  salida$subclase <- if (!is.na(col_sub)) as.character(datos[[col_sub]]) else NA_character_
  salida$label <- if (!is.na(col_label)) as.character(datos[[col_label]]) else salida$id_imagen

  archivo <- if (!is.na(col_file)) as.character(datos[[col_file]]) else salida$id_imagen
  if (!is.null(carpeta_imagenes)) {
    salida$ruta <- file.path(carpeta_imagenes, archivo)
  } else {
    salida$ruta <- archivo
  }

  salida
}

#' Mapear taxonomía DERM12345 a clase computacional
#'
#' Crea una columna `clase_binaria` con valores `benign`, `malignant` o
#' `indeterminate`, según la información disponible de malignidad o superclase.
#'
#' @param metadata Data frame preparado o tabla compatible.
#' @param conservar_indeterminate Si `TRUE`, conserva `indeterminate`; si `FALSE`, lo excluye.
#' @return Data frame con columna `clase_binaria`.
#' @export
mapear_taxonomia_derm12345 <- function(metadata, conservar_indeterminate = TRUE) {
  if (!is.data.frame(metadata)) stop("metadata debe ser un data.frame.", call. = FALSE)
  datos <- metadata
  if (!"malignidad" %in% names(datos) || !"superclase" %in% names(datos)) {
    datos <- preparar_metadata_derm12345(datos)
  }

  texto <- paste(datos$malignidad, datos$superclase, datos$clase_principal_1, datos$clase_principal_2, sep = " ")
  texto <- normalizar_texto_ds(texto)

  clase <- rep(NA_character_, nrow(datos))
  clase[grepl("indeterminate|actinic", texto)] <- "indeterminate"
  clase[grepl("malignant|malign|melanoma|carcinoma|sarcoma|bowen|paget|squamous|basal|cutaneous_horn", texto)] <- "malignant"
  clase[grepl("benign|banal|dysplastic|lentigo|nevus|keratosis|dermatofibroma|angioma|hemangioma|lymphangioma|granuloma", texto) & is.na(clase)] <- "benign"

  datos$clase_binaria <- clase
  if (!conservar_indeterminate) {
    datos <- datos[!is.na(datos$clase_binaria) & datos$clase_binaria != "indeterminate", , drop = FALSE]
  }
  rownames(datos) <- NULL
  datos
}

#' Crear escenario experimental DERM12345
#'
#' Genera una muestra para entrenamiento exploratorio: completa, balanceada o
#' desbalanceada controlada.
#'
#' @param metadata Data frame con columna `clase_binaria`.
#' @param escenario Uno de `completo`, `balanceado` o `desbalanceado_controlado`.
#' @param n_por_clase Número por clase para escenario balanceado.
#' @param proporcion_malignant Proporción aproximada de `malignant` en escenario desbalanceado.
#' @param n_total Tamaño total para escenario desbalanceado. Si es `NULL`, usa todos los casos disponibles.
#' @param semilla Semilla reproducible.
#' @return Data frame muestreado.
#' @export
crear_escenario_derm12345 <- function(metadata,
                                      escenario = c("completo", "balanceado", "desbalanceado_controlado"),
                                      n_por_clase = 1000,
                                      proporcion_malignant = 0.15,
                                      n_total = NULL,
                                      semilla = 123) {
  escenario <- match.arg(escenario)
  validar_columnas(metadata, "clase_binaria", "metadata")
  datos <- metadata[metadata$clase_binaria %in% c("benign", "malignant"), , drop = FALSE]
  if (nrow(datos) == 0) stop("No hay casos benign/malignant disponibles.", call. = FALSE)
  set.seed(semilla)

  if (escenario == "completo") {
    return(datos)
  }

  benign <- datos[datos$clase_binaria == "benign", , drop = FALSE]
  malignant <- datos[datos$clase_binaria == "malignant", , drop = FALSE]

  if (escenario == "balanceado") {
    n <- min(n_por_clase, nrow(benign), nrow(malignant))
    if (n == 0) stop("El escenario balanceado requiere ambas clases.", call. = FALSE)
    idx_b <- sample(seq_len(nrow(benign)), n)
    idx_m <- sample(seq_len(nrow(malignant)), n)
    salida <- rbind(benign[idx_b, , drop = FALSE], malignant[idx_m, , drop = FALSE])
  } else {
    if (is.null(n_total)) n_total <- nrow(datos)
    n_m <- min(nrow(malignant), max(1, round(n_total * proporcion_malignant)))
    n_b <- min(nrow(benign), max(1, n_total - n_m))
    salida <- rbind(
      benign[sample(seq_len(nrow(benign)), n_b), , drop = FALSE],
      malignant[sample(seq_len(nrow(malignant)), n_m), , drop = FALSE]
    )
  }

  salida <- salida[sample(seq_len(nrow(salida))), , drop = FALSE]
  rownames(salida) <- NULL
  salida
}
