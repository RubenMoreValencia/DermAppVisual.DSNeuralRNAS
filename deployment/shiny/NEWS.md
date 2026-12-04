# DermAppVisual.DSNeuralRNAS deploy v0.2.6.1

## Correccion shinyapps.io

- Se agrega `R/00_utilidades.R` a la carpeta limpia de despliegue.
- Corrige el error en linea: `could not find function "validar_columnas"`.
- Incluye utilidades internas requeridas por las funciones de matriz visual y prediccion:
  - `validar_columnas()`
  - `normalizar_texto_ds()`
  - `buscar_columna()`
  - `normalizar_columnas_numericas()`
  - `aplicar_normalizacion_aprendida()`
  - `moda_simple()`
  - `columnas_rasgos_numericos()`

## Nota

No cambia el modelo ni la politica operativa. Solo completa la carpeta de publicacion para shinyapps.io.
