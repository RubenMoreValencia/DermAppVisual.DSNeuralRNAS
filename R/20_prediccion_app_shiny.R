#' Crear directorios de trabajo para revision en App
#'
#' @param salida_dir Carpeta base de salida de la App.
#' @return Invisiblemente la ruta base.
#' @export
crear_directorios_app_dermappvisual <- function(salida_dir = "outputs_app") {
  dir.create(salida_dir, recursive = TRUE, showWarnings = FALSE)
  for (sub in c("uploads", "png128", "reportes", "predicciones")) {
    dir.create(file.path(salida_dir, sub), recursive = TRUE, showWarnings = FALSE)
  }
  invisible(salida_dir)
}

#' Preparar imagen de usuario como PNG 128x128
#'
#' Lee una imagen PNG, JPG o JPEG subida por el usuario, la convierte a RGB,
#' la redimensiona a 128 x 128 y la guarda como PNG. Esta preparacion mantiene
#' el mismo criterio operativo usado por la base DERM12345 derivada PNG128.
#'
#' @param ruta_imagen Ruta local temporal de la imagen subida.
#' @param salida_dir Carpeta base de salidas de la App.
#' @param id_imagen Identificador opcional. Si es `NULL`, se genera uno.
#' @param tamano Tamano final cuadrado. Por defecto 128.
#' @param conservar_aspecto Si `TRUE`, conserva proporcion y agrega relleno.
#' @return Lista con ruta PNG128, dimensiones y metadata de preparacion.
#' @export
preparar_imagen_usuario_png128 <- function(ruta_imagen,
                                           salida_dir = "outputs_app",
                                           id_imagen = NULL,
                                           tamano = 128,
                                           conservar_aspecto = TRUE) {
  if (!file.exists(ruta_imagen)) {
    stop("No existe ruta_imagen: ", ruta_imagen, call. = FALSE)
  }
  if (is.null(id_imagen) || is.na(id_imagen) || !nzchar(id_imagen)) {
    id_imagen <- paste0("usuario_", format(Sys.time(), "%Y%m%d_%H%M%S"))
  }
  crear_directorios_app_dermappvisual(salida_dir)
  img <- leer_imagen_rgb(ruta_imagen)
  dim_original <- dim(img)
  img128 <- redimensionar_imagen_rgb(
    img,
    alto = tamano,
    ancho = tamano,
    conservar_aspecto = conservar_aspecto
  )
  ruta_png <- file.path(salida_dir, "png128", paste0(id_imagen, "_128x128.png"))
  guardar_png_rgb(img128, ruta_png)

  list(
    id_imagen = id_imagen,
    ruta_original = ruta_imagen,
    ruta_png128 = ruta_png,
    dim_original = dim_original,
    dim_png128 = dim(img128),
    tamano = tamano,
    conservar_aspecto = conservar_aspecto,
    fecha = Sys.time()
  )
}

#' Construir matriz visual para una imagen de usuario
#'
#' @param prep Objeto generado por `preparar_imagen_usuario_png128()`.
#' @param grilla_bloques Numero de bloques por eje.
#' @return Data frame de una fila con rasgos visuales.
#' @export
construir_matriz_usuario_png128 <- function(prep, grilla_bloques = 4) {
  if (is.null(prep$ruta_png128) || !file.exists(prep$ruta_png128)) {
    stop("prep no contiene ruta_png128 valida.", call. = FALSE)
  }
  datos <- data.frame(
    id_imagen = prep$id_imagen,
    ruta = prep$ruta_png128,
    label = NA_character_,
    clase_binaria = NA_character_,
    split = "usuario_app",
    stringsAsFactors = FALSE
  )
  construir_matriz_visual(
    datos,
    grilla_bloques = grilla_bloques,
    continuar_con_error = FALSE,
    tamano_trabajo = NULL,
    mostrar_progreso = FALSE,
    nombre_etapa = "imagen usuario app"
  )
}

#' Extraer modelo de coherencia desde objeto de base completa
#'
#' @param objeto_base Objeto v0.2.1 o lista que contiene `objeto_base_completa`.
#' @return Modelo de coherencia visual DSNeuralRNAS.
.extraer_modelo_coherencia_app <- function(objeto_base) {
  modelo <- NULL
  if (!is.null(objeto_base$modelo)) modelo <- objeto_base$modelo
  if (is.null(modelo) && !is.null(objeto_base$objeto_base_completa$modelo)) {
    modelo <- objeto_base$objeto_base_completa$modelo
  }
  if (is.null(modelo)) {
    stop("No se encontro el modelo de coherencia visual en el objeto base v0.2.1.", call. = FALSE)
  }
  modelo
}

#' Extraer politica base de coherencia desde objeto de base completa
#'
#' @param objeto_base Objeto v0.2.1 o lista que contiene `objeto_base_completa`.
#' @return Data frame con politica calibrada base.
.extraer_politica_base_app <- function(objeto_base) {
  pol <- NULL
  if (!is.null(objeto_base$politica_balanceada)) pol <- objeto_base$politica_balanceada
  if (is.null(pol) && !is.null(objeto_base$objeto_base_completa$politica_balanceada)) {
    pol <- objeto_base$objeto_base_completa$politica_balanceada
  }
  if (is.null(pol)) {
    stop("No se encontro politica_balanceada en el objeto base v0.2.1.", call. = FALSE)
  }
  pol
}

#' Extraer politica de desbalance operativo
#'
#' @param objeto_operativo Objeto operativo v0.2.4.
#' @param perfil Perfil solicitado: `auto`, `sensible`, `balanceado` o `estricto`.
#' @return Lista con perfil y politica de desbalance.
.extraer_politica_desbalance_app <- function(objeto_operativo,
                                             perfil = c("auto", "sensible", "balanceado", "estricto")) {
  perfil <- match.arg(perfil)
  if (!is.null(objeto_operativo$objeto_operativo)) {
    objeto_operativo <- objeto_operativo$objeto_operativo
  }
  if (perfil == "auto") {
    perfil <- if (!is.null(objeto_operativo$perfil_operativo)) objeto_operativo$perfil_operativo else "balanceado"
  }
  politicas <- objeto_operativo$politicas_graduales
  if (!is.null(politicas) && !is.null(politicas[[perfil]])) {
    pol <- politicas[[perfil]]
  } else if (!is.null(objeto_operativo$politica_operativa)) {
    pol <- objeto_operativo$politica_operativa
    if (!is.null(pol$perfil_desbalance[1]) && !is.na(pol$perfil_desbalance[1])) {
      perfil <- as.character(pol$perfil_desbalance[1])
    }
  } else {
    stop("No se encontro politica gradual ni politica_operativa para perfil: ", perfil, call. = FALSE)
  }
  list(perfil = perfil, politica = pol)
}

#' Extraer decision operativa de test desde objeto v0.2.4
#'
#' @param objeto_operativo Objeto operativo v0.2.4 o envoltorio.
#' @return Data frame de decision test operativa.
.extraer_decision_operativa_app <- function(objeto_operativo) {
  if (!is.null(objeto_operativo$objeto_operativo)) {
    objeto_operativo <- objeto_operativo$objeto_operativo
  }
  decision <- objeto_operativo$decision_test_operativa
  if (is.null(decision) && !is.null(objeto_operativo$decision_test_balanceada)) {
    decision <- objeto_operativo$decision_test_balanceada
  }
  if (is.null(decision)) {
    stop("No se encontro decision_test_operativa en el modelo operativo v0.2.4.", call. = FALSE)
  }
  as.data.frame(decision, stringsAsFactors = FALSE)
}

#' Resolver ruta de modelo para App Shiny
#'
#' Busca un archivo RDS usando la ruta indicada y, si no existe, prueba
#' ubicaciones relativas comunes cuando Shiny se ejecuta desde `app/`.
#'
#' @param ruta Ruta escrita por el usuario o ruta temporal de `fileInput`.
#' @param etiqueta Nombre descriptivo para mensajes de error.
#' @return Ruta normalizada existente.
#' @export
resolver_ruta_modelo_app <- function(ruta, etiqueta = "modelo") {
  if (is.null(ruta) || is.na(ruta) || !nzchar(trimws(ruta))) {
    stop("Ruta vacia para ", etiqueta, ".", call. = FALSE)
  }
  ruta <- path.expand(trimws(ruta))
  candidatos <- unique(c(
    ruta,
    normalizePath(ruta, winslash = "/", mustWork = FALSE),
    file.path(getwd(), ruta),
    file.path(dirname(getwd()), ruta),
    file.path(dirname(dirname(getwd())), ruta),
    file.path("..", ruta),
    file.path("..", "..", ruta)
  ))
  existe <- vapply(candidatos, file.exists, logical(1))
  if (any(existe)) {
    return(normalizePath(candidatos[which(existe)[1]], winslash = "/", mustWork = TRUE))
  }
  stop(
    "No se encontro ", etiqueta, ". Ruta recibida: ", ruta,
    "\nDirectorio actual de Shiny: ", getwd(),
    "\nSugerencia: use el boton para subir el archivo .rds o escriba la ruta absoluta.",
    call. = FALSE
  )
}

#' Diagnosticar rutas de modelos para la App
#'
#' @param ruta_modelo_base Ruta del modelo base.
#' @param ruta_modelo_operativo Ruta del modelo operativo.
#' @return Data frame con estado de rutas.
#' @export
diagnosticar_rutas_modelos_app <- function(ruta_modelo_base, ruta_modelo_operativo) {
  data.frame(
    modelo = c("base_completa_v021", "operativo_v024"),
    ruta_ingresada = c(ruta_modelo_base, ruta_modelo_operativo),
    existe_directa = c(file.exists(path.expand(ruta_modelo_base)), file.exists(path.expand(ruta_modelo_operativo))),
    ruta_resuelta = c(
      tryCatch(resolver_ruta_modelo_app(ruta_modelo_base, "modelo base"), error = function(e) NA_character_),
      tryCatch(resolver_ruta_modelo_app(ruta_modelo_operativo, "modelo operativo"), error = function(e) NA_character_)
    ),
    stringsAsFactors = FALSE
  )
}

#' Cargar objetos de modelo para la App
#'
#' @param ruta_modelo_base Ruta RDS del modelo base completa v0.2.1.
#' @param ruta_modelo_operativo Ruta RDS del modelo operativo v0.2.4.
#' @return Lista con objetos cargados.
#' @export
cargar_modelos_dermappvisual_app <- function(ruta_modelo_base = "outputs_base_completa/modelos/modelo_dermappvisual_base_completa_png128_v021.rds",
                                             ruta_modelo_operativo = "outputs_base_completa/modelos/modelo_dermappvisual_operativo_desbalance_v024.rds") {
  ruta_base_resuelta <- resolver_ruta_modelo_app(ruta_modelo_base, "modelo base completa v0.2.1")
  ruta_operativa_resuelta <- resolver_ruta_modelo_app(ruta_modelo_operativo, "modelo operativo v0.2.4")

  base <- readRDS(ruta_base_resuelta)
  operativo <- readRDS(ruta_operativa_resuelta)

  # Validaciones suaves para entregar mensajes mas claros dentro de Shiny.
  invisible(.extraer_modelo_coherencia_app(base))
  invisible(.extraer_politica_base_app(base))
  invisible(.extraer_decision_operativa_app(operativo))

  list(
    base = base,
    operativo = operativo,
    ruta_modelo_base = ruta_base_resuelta,
    ruta_modelo_operativo = ruta_operativa_resuelta,
    fecha_carga = Sys.time()
  )
}

#' Predecir una imagen subida con modelo operativo DermAppVisual
#'
#' Convierte internamente la imagen a PNG 128x128, extrae rasgos visuales,
#' calcula coherencia multirrepresentacional y aplica la politica operativa
#' DSNeuralRNAS seleccionada para la base completa. No produce diagnostico
#' clinico; devuelve una decision computacional exploratoria y una frontera de
#' revision cuando corresponde.
#'
#' @param ruta_imagen Ruta de imagen PNG/JPG/JPEG.
#' @param objetos_modelo Lista producida por `cargar_modelos_dermappvisual_app()`.
#' @param salida_dir Carpeta de salida.
#' @param perfil_desbalance Perfil operativo: `auto`, `sensible`, `balanceado`, `estricto`.
#' @param grilla_bloques Numero de bloques por eje.
#' @param conservar_aspecto Si `TRUE`, conserva proporcion al convertir a PNG128.
#' @return Lista con preparacion, matriz visual, predicciones y decision final.
#' @export
predecir_imagen_usuario_dermappvisual <- function(ruta_imagen,
                                                  objetos_modelo,
                                                  salida_dir = "outputs_app",
                                                  perfil_desbalance = c("auto", "sensible", "balanceado", "estricto"),
                                                  grilla_bloques = 4,
                                                  conservar_aspecto = TRUE) {
  perfil_desbalance <- match.arg(perfil_desbalance)
  if (is.null(objetos_modelo$base) || is.null(objetos_modelo$operativo)) {
    stop("objetos_modelo debe provenir de cargar_modelos_dermappvisual_app().", call. = FALSE)
  }

  id <- paste0("revision_", format(Sys.time(), "%Y%m%d_%H%M%S"))
  prep <- preparar_imagen_usuario_png128(
    ruta_imagen = ruta_imagen,
    salida_dir = salida_dir,
    id_imagen = id,
    tamano = 128,
    conservar_aspecto = conservar_aspecto
  )
  matriz <- construir_matriz_usuario_png128(prep, grilla_bloques = grilla_bloques)
  modelo <- .extraer_modelo_coherencia_app(objetos_modelo$base)
  politica_base <- .extraer_politica_base_app(objetos_modelo$base)
  pol_desbalance <- .extraer_politica_desbalance_app(objetos_modelo$operativo, perfil_desbalance)

  pred <- predecir_coherencia_visual_ds(modelo, matriz)
  decision_base <- aplicar_politica_coherencia_visual_calibrada(
    pred,
    politica_base,
    umbral_prob = 0.55,
    umbral_margen = 0.10,
    umbral_acuerdo = 0.60,
    balance_minimo = 2,
    usar_regla_critica_o = TRUE
  )

  pol <- pol_desbalance$politica
  decision_final <- aplicar_control_desbalance_malignant(
    decision_base,
    umbral_prob_malignant = pol$umbral_prob_malignant[1],
    umbral_margen_malignant = pol$umbral_margen_malignant[1],
    min_apoyo_fuerte_malignant = pol$min_apoyo_fuerte_malignant[1],
    etiqueta_politica = paste0("app_operativa_", pol_desbalance$perfil)
  )

  decision_final$ruta_png128 <- prep$ruta_png128
  decision_final$perfil_desbalance_app <- pol_desbalance$perfil
  decision_final$alcance <- "exploratorio_computacional_no_clinico"

  ruta_pred <- file.path(salida_dir, "predicciones", paste0(id, "_decision.csv"))
  utils::write.csv(decision_final, ruta_pred, row.names = FALSE)
  ruta_reporte <- generar_reporte_revision_imagen_usuario(
    decision_final,
    prep,
    archivo = file.path(salida_dir, "reportes", paste0(id, "_reporte.md"))
  )

  list(
    preparacion = prep,
    matriz_visual = matriz,
    prediccion = pred,
    decision_base = decision_base,
    decision_final = decision_final,
    politica_desbalance = pol,
    perfil_desbalance = pol_desbalance$perfil,
    ruta_prediccion = ruta_pred,
    ruta_reporte = ruta_reporte
  )
}

#' Generar reporte markdown para revision de imagen de usuario
#'
#' @param decision Data frame de decision final de una imagen.
#' @param prep Objeto de preparacion PNG128.
#' @param archivo Ruta del reporte.
#' @return Ruta del reporte generado.
generar_reporte_revision_imagen_usuario <- function(decision,
                                                    prep,
                                                    archivo = "outputs_app/reportes/reporte_revision_imagen.md") {
  dir.create(dirname(archivo), recursive = TRUE, showWarnings = FALSE)
  d <- as.data.frame(decision, stringsAsFactors = FALSE)
  if (nrow(d) == 0) stop("decision esta vacia.", call. = FALSE)
  fila <- d[1, , drop = FALSE]

  lineas <- c(
    "# Revision de imagen - DermAppVisual.DSNeuralRNAS",
    "",
    "## Alcance",
    "Este reporte corresponde a una revision computacional exploratoria. No constituye diagnostico clinico ni reemplaza evaluacion medica especializada.",
    "",
    "## Preparacion de imagen",
    paste0("- ID: ", prep$id_imagen),
    paste0("- PNG 128x128 generado: ", prep$ruta_png128),
    paste0("- Dimension original: ", paste(prep$dim_original, collapse = " x ")),
    paste0("- Dimension operativa: ", paste(prep$dim_png128, collapse = " x ")),
    "",
    "## Decision computacional",
    paste0("- Clase predicha: ", fila$clase_predicha),
    paste0("- Zona de decision: ", fila$zona_decision),
    paste0("- Motivo: ", fila$motivo_decision),
    paste0("- Coherencia benign: ", round(as.numeric(fila$coherencia_benign), 4)),
    paste0("- Coherencia malignant: ", round(as.numeric(fila$coherencia_malignant), 4)),
    paste0("- Probabilidad dominante: ", round(as.numeric(fila$prob_max), 4)),
    paste0("- Margen: ", round(as.numeric(fila$margen), 4)),
    paste0("- Acuerdo entre representaciones: ", round(as.numeric(fila$acuerdo_representaciones), 4)),
    paste0("- Perfil operativo: ", fila$perfil_desbalance_app),
    "",
    "## Lectura metodologica",
    if (identical(as.character(fila$zona_decision[1]), "decision_aceptada")) {
      "La politica operativa encontro estabilidad suficiente para aceptar la decision computacional. Esta salida no constituye diagnostico clinico."
    } else if (identical(as.character(fila$zona_decision[1]), "frontera_revision")) {
      "La revision computacional se mantiene en frontera. La clase predicha se conserva, pero la politica operativa requiere revision por sensibilidad, margen, conflicto visual o evidencia insuficiente. Esta salida no constituye diagnostico clinico."
    } else {
      "La zona de decision no esta reconocida. Se requiere revision del resultado computacional antes de su interpretacion."
    },
    "",
    "## Familias visuales",
    "La revision usa color, forma, borde, textura y contraste como evidencias parciales comparables dentro de la matriz de coherencia visual DSNeuralRNAS."
  )
  writeLines(lineas, archivo, useBytes = TRUE)
  archivo
}


#' Extraer decision operativa de test desde objeto v0.2.4 para uso publico
#'
#' @param objeto_operativo Objeto operativo v0.2.4 o envoltorio.
#' @return Data frame de decision test operativa.
#' @export
extraer_decision_operativa_app <- function(objeto_operativo) {
  .extraer_decision_operativa_app(objeto_operativo)
}

#' Resumir test operativo para la App
#'
#' @param decision_test Data frame de decision test operativa.
#' @return Lista con tablas principales y metricas de zona.
#' @export
resumir_test_operativo_app <- function(decision_test) {
  d <- as.data.frame(decision_test, stringsAsFactors = FALSE)
  requeridas <- c("clase_real", "clase_predicha", "zona_decision")
  faltantes <- setdiff(requeridas, names(d))
  if (length(faltantes) > 0) {
    stop("Faltan columnas en decision_test: ", paste(faltantes, collapse = ", "), call. = FALSE)
  }
  aceptadas <- d[d$zona_decision == "decision_aceptada", , drop = FALSE]
  frontera <- d[d$zona_decision == "frontera_revision", , drop = FALSE]
  errores <- d[d$clase_real != d$clase_predicha, , drop = FALSE]
  fp_mal <- d[d$clase_real == "benign" & d$clase_predicha == "malignant", , drop = FALSE]
  fn_mal <- d[d$clase_real == "malignant" & d$clase_predicha == "benign", , drop = FALSE]

  data.frame_resumen <- data.frame(
    indicador = c(
      "n_total", "decision_aceptada", "frontera_revision",
      "accuracy_aceptadas", "accuracy_frontera",
      "errores_totales", "fp_malignant", "fn_malignant"
    ),
    valor = c(
      nrow(d), nrow(aceptadas), nrow(frontera),
      ifelse(nrow(aceptadas) == 0, NA, mean(aceptadas$clase_real == aceptadas$clase_predicha)),
      ifelse(nrow(frontera) == 0, NA, mean(frontera$clase_real == frontera$clase_predicha)),
      nrow(errores), nrow(fp_mal), nrow(fn_mal)
    ),
    stringsAsFactors = FALSE
  )

  list(
    resumen = data.frame_resumen,
    matriz_global = as.data.frame.matrix(table(d$clase_real, d$clase_predicha)),
    matriz_aceptadas = as.data.frame.matrix(table(aceptadas$clase_real, aceptadas$clase_predicha)),
    matriz_frontera = as.data.frame.matrix(table(frontera$clase_real, frontera$clase_predicha)),
    zonas = as.data.frame(table(d$zona_decision), stringsAsFactors = FALSE),
    fp_malignant_zona = as.data.frame(table(fp_mal$zona_decision), stringsAsFactors = FALSE),
    fn_malignant_zona = as.data.frame(table(fn_mal$zona_decision), stringsAsFactors = FALSE)
  )
}

#' Tabla compacta de decision para mostrar en App
#'
#' @param decision Data frame de decision final.
#' @return Data frame compacto.
#' @export
tabla_decision_app <- function(decision) {
  d <- as.data.frame(decision, stringsAsFactors = FALSE)
  cols <- c(
    "clase_predicha", "zona_decision", "motivo_decision",
    "coherencia_benign", "coherencia_malignant", "prob_max", "margen",
    "acuerdo_representaciones", "familias_a_favor_benign",
    "familias_a_favor_malignant", "familia_dominante",
    "subtipo_coherencia_visual", "control_desbalance_malignant",
    "perfil_desbalance_app"
  )
  cols <- intersect(cols, names(d))
  out <- d[1, cols, drop = FALSE]
  num <- vapply(out, is.numeric, logical(1))
  out[num] <- lapply(out[num], function(x) round(x, 4))
  out
}

#' Tabla vertical amigable de decision para App Shiny
#'
#' Convierte la decision de una imagen en pares campo-valor. Esta estructura
#' evita desbordes horizontales cuando la salida contiene muchos indicadores.
#'
#' @param decision Data frame de decision final de una imagen.
#' @return Data frame con columnas `campo` y `valor`.
#' @export
tabla_decision_vertical_app <- function(decision) {
  d <- tabla_decision_app(decision)
  if (nrow(d) == 0) {
    return(data.frame(campo = character(0), valor = character(0), stringsAsFactors = FALSE))
  }
  campos <- names(d)
  valores <- vapply(d[1, campos, drop = FALSE], function(x) {
    if (length(x) == 0 || is.null(x) || is.na(x[1])) return(NA_character_)
    as.character(x[1])
  }, character(1))
  etiquetas <- c(
    clase_predicha = "Clase predicha",
    zona_decision = "Zona de decision",
    motivo_decision = "Motivo de decision",
    coherencia_benign = "Coherencia benign",
    coherencia_malignant = "Coherencia malignant",
    prob_max = "Probabilidad dominante",
    margen = "Margen",
    acuerdo_representaciones = "Acuerdo representaciones",
    familias_a_favor_benign = "Familias a favor benign",
    familias_a_favor_malignant = "Familias a favor malignant",
    familia_dominante = "Familia dominante",
    subtipo_coherencia_visual = "Subtipo coherencia visual",
    control_desbalance_malignant = "Control desbalance malignant",
    perfil_desbalance_app = "Perfil operativo"
  )
  data.frame(
    campo = ifelse(campos %in% names(etiquetas), unname(etiquetas[campos]), campos),
    valor = valores,
    stringsAsFactors = FALSE
  )
}

#' Resumen ejecutivo de decision para tarjetas Shiny
#'
#' @param decision Data frame de decision final de una imagen.
#' @return Lista con campos principales para renderizar tarjetas.
#' @export
resumen_decision_tarjetas_app <- function(decision) {
  d <- as.data.frame(decision, stringsAsFactors = FALSE)
  if (nrow(d) == 0) stop("decision esta vacia.", call. = FALSE)
  fila <- d[1, , drop = FALSE]
  valor <- function(nombre, defecto = NA_character_) {
    if (!nombre %in% names(fila)) return(defecto)
    x <- fila[[nombre]][1]
    if (is.null(x) || length(x) == 0 || is.na(x)) return(defecto)
    x
  }
  numero <- function(nombre) {
    x <- suppressWarnings(as.numeric(valor(nombre, NA_real_)))
    if (is.na(x)) return(NA_real_)
    round(x, 4)
  }
  list(
    clase_predicha = as.character(valor("clase_predicha", "no_disponible")),
    zona_decision = as.character(valor("zona_decision", "no_disponible")),
    motivo_decision = as.character(valor("motivo_decision", "no_disponible")),
    coherencia_benign = numero("coherencia_benign"),
    coherencia_malignant = numero("coherencia_malignant"),
    prob_max = numero("prob_max"),
    margen = numero("margen"),
    acuerdo_representaciones = numero("acuerdo_representaciones"),
    familia_dominante = as.character(valor("familia_dominante", "no_disponible")),
    control_desbalance_malignant = as.character(valor("control_desbalance_malignant", "sin_cambio")),
    perfil_desbalance_app = as.character(valor("perfil_desbalance_app", "auto")),
    subtipo_coherencia_visual = as.character(valor("subtipo_coherencia_visual", "no_disponible"))
  )
}
