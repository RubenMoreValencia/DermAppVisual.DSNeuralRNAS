#' Leer una imagen como arreglo RGB
#'
#' Lee una imagen PNG o JPG/JPEG y devuelve un arreglo numérico RGB con valores
#' entre 0 y 1. Si la imagen contiene canal alfa, el canal alfa se descarta.
#'
#' @param ruta Ruta local de la imagen.
#' @return Arreglo numérico de dimensión alto x ancho x 3.
#' @details
#' Esta función requiere el paquete `png` para imágenes PNG o `jpeg` para
#' imágenes JPG/JPEG. No realiza diagnóstico visual; solo prepara la imagen
#' para extracción de rasgos computacionales.
#' @examples
#' \dontrun{
#' img <- leer_imagen_rgb("imagen.png")
#' dim(img)
#' }
#' @export
leer_imagen_rgb <- function(ruta) {
  if (!file.exists(ruta)) {
    stop("No existe la imagen: ", ruta, call. = FALSE)
  }

  ext <- tolower(tools::file_ext(ruta))
  if (ext == "png") {
    if (!requireNamespace("png", quietly = TRUE)) {
      stop("Para leer PNG instale el paquete 'png'.", call. = FALSE)
    }
    img <- png::readPNG(ruta)
  } else if (ext %in% c("jpg", "jpeg")) {
    if (!requireNamespace("jpeg", quietly = TRUE)) {
      stop("Para leer JPG/JPEG instale el paquete 'jpeg'.", call. = FALSE)
    }
    img <- jpeg::readJPEG(ruta)
  } else {
    stop("Formato no soportado. Use PNG, JPG o JPEG.", call. = FALSE)
  }

  if (length(dim(img)) == 2) {
    img <- array(rep(img, 3), dim = c(dim(img)[1], dim(img)[2], 3))
  }
  if (length(dim(img)) != 3 || dim(img)[3] < 3) {
    stop("La imagen no pudo interpretarse como RGB.", call. = FALSE)
  }

  img <- img[, , 1:3, drop = FALSE]
  img[img < 0] <- 0
  img[img > 1] <- 1
  img
}

#' Normalizar una imagen RGB
#'
#' Asegura rango numérico entre 0 y 1 y conserva tres canales RGB.
#'
#' @param imagen Arreglo de imagen.
#' @return Arreglo RGB normalizado.
#' @export
normalizar_imagen_rgb <- function(imagen) {
  if (length(dim(imagen)) != 3 || dim(imagen)[3] < 3) {
    stop("imagen debe ser un arreglo alto x ancho x canales RGB.", call. = FALSE)
  }
  salida <- imagen[, , 1:3, drop = FALSE]
  maximo <- max(salida, na.rm = TRUE)
  if (is.finite(maximo) && maximo > 1) salida <- salida / 255
  salida[is.na(salida)] <- 0
  salida[salida < 0] <- 0
  salida[salida > 1] <- 1
  salida
}

#' Redimensionar imagen RGB con R base
#'
#' Redimensiona una imagen RGB a una dimension fija. Puede preservar la proporcion
#' original mediante relleno con fondo neutro, evitando deformacion de la lesion.
#'
#' @param imagen Arreglo RGB alto x ancho x 3.
#' @param alto Alto final en pixeles.
#' @param ancho Ancho final en pixeles.
#' @param conservar_aspecto Si `TRUE`, conserva proporcion y agrega relleno.
#' @param fondo Valor del fondo cuando se conserva aspecto. Por defecto 1.
#' @return Arreglo RGB redimensionado.
#' @export
redimensionar_imagen_rgb <- function(imagen,
                                     alto = 128,
                                     ancho = 128,
                                     conservar_aspecto = TRUE,
                                     fondo = 1) {
  img <- normalizar_imagen_rgb(imagen)
  alto <- as.integer(alto); ancho <- as.integer(ancho)
  if (alto <= 0 || ancho <= 0) stop("alto y ancho deben ser positivos.", call. = FALSE)

  escalar_nn <- function(x, nuevo_alto, nuevo_ancho) {
    filas <- round(seq(1, dim(x)[1], length.out = nuevo_alto))
    cols <- round(seq(1, dim(x)[2], length.out = nuevo_ancho))
    filas <- pmin(pmax(filas, 1), dim(x)[1])
    cols <- pmin(pmax(cols, 1), dim(x)[2])
    x[filas, cols, , drop = FALSE]
  }

  if (!isTRUE(conservar_aspecto)) {
    return(escalar_nn(img, alto, ancho))
  }

  h0 <- dim(img)[1]; w0 <- dim(img)[2]
  escala <- min(alto / h0, ancho / w0)
  h1 <- max(1L, min(alto, round(h0 * escala)))
  w1 <- max(1L, min(ancho, round(w0 * escala)))
  img_red <- escalar_nn(img, h1, w1)

  salida <- array(fondo, dim = c(alto, ancho, 3))
  fila_ini <- floor((alto - h1) / 2) + 1L
  col_ini <- floor((ancho - w1) / 2) + 1L
  salida[fila_ini:(fila_ini + h1 - 1L), col_ini:(col_ini + w1 - 1L), ] <- img_red
  salida
}

#' Guardar imagen RGB como PNG
#'
#' Guarda un arreglo RGB normalizado en formato PNG sin recomprimir como JPEG.
#'
#' @param imagen Arreglo RGB.
#' @param ruta_salida Ruta del archivo PNG de salida.
#' @return Invisiblemente la ruta de salida.
#' @export
guardar_png_rgb <- function(imagen, ruta_salida) {
  if (!requireNamespace("png", quietly = TRUE)) {
    stop("Para guardar PNG instale el paquete 'png'.", call. = FALSE)
  }
  dir.create(dirname(ruta_salida), recursive = TRUE, showWarnings = FALSE)
  img <- normalizar_imagen_rgb(imagen)
  png::writePNG(img, target = ruta_salida)
  invisible(ruta_salida)
}
