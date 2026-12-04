# DermAppVisual.DSNeuralRNAS - carpeta limpia de despliegue v0.2.6.1

App Shiny para revision computacional exploratoria de imagenes de piel con el modelo operativo DermAppVisual.DSNeuralRNAS.

## Archivos requeridos antes de publicar

Copiar en `modelos/`:

- `modelo_dermappvisual_base_completa_png128_v021.rds`
- `modelo_dermappvisual_operativo_desbalance_v024.rds`

## Ejecucion local

```r
install.packages(c("shiny", "png", "jpeg"))
shiny::runApp(".")
```

## Publicacion shinyapps.io

```r
install.packages("rsconnect")
library(rsconnect)
rsconnect::deployApp(appDir = ".", appName = "DermAppVisualDSNeuralRNAS", forceUpdate = TRUE)
```

## Correccion v0.2.6.1

Esta version incluye `R/00_utilidades.R`, necesario para evitar el error en shinyapps.io:

```text
could not find function "validar_columnas"
```

Alcance: revision computacional exploratoria, no diagnostico clinico.
