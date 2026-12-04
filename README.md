# DermAppVisual.DSNeuralRNAS

Proyecto base en R para aprendizaje visual exploratorio dentro del ecosistema DSNeuralRNAS.

## Propósito

DermAppVisual.DSNeuralRNAS organiza una arquitectura inicial para trabajar con imágenes RGB, construir una matriz visual, generar una matriz de coherencia visual, entrenar un modelo base interpretable, aplicar política adaptativa, identificar frontera de revisión y producir trazabilidad compatible con una lectura ADTR.

El proyecto es académico y exploratorio. No emite diagnóstico clínico ni reemplaza evaluación profesional.

## Flujo principal

1. Preparar metadatos de DERM12345.
2. Mapear taxonomía binaria: `benign` / `malignant`, conservando `indeterminate` como frontera taxonómica.
3. Crear escenarios experimentales: balanceado, desbalanceado controlado o completo.
4. Leer imágenes RGB y extraer rasgos visuales compactos.
5. Construir matriz de coherencia visual.
6. Entrenar modelo base de centroides.
7. Aplicar política adaptativa por probabilidad y margen.
8. Identificar frontera de revisión.
9. Construir trazabilidad ADTR visual.
10. Generar reporte técnico exploratorio.

## Estructura

```text
R/                  Funciones documentadas del paquete
scripts/            Flujos ejecutables reproducibles
outputs/            Salidas generadas por el experimento
tests/testthat/     Validaciones mínimas
app/                Espacio reservado para Shiny posterior
inst/plantillas/    Textos metodológicos reutilizables
```

## Instalación local

```r
# Desde RStudio, ubicarse en la carpeta del proyecto
# install.packages("devtools") # si no está instalado
# install.packages(c("png", "jpeg", "testthat")) # opcional para lectura y pruebas

devtools::document()
devtools::load_all()
devtools::test()
```

## Ejecución de ejemplo

```r
source("scripts/01_ejecutar_experimento_base.R")
source("scripts/02_validacion_minima.R")
```

El script base genera un ejemplo sintético mínimo para verificar el flujo sin requerir todavía la descarga completa de DERM12345.

## Advertencia metodológica

Este paquete trabaja decisiones computacionales exploratorias. La frontera de revisión debe interpretarse como prudencia metodológica, no como confirmación clínica.


## Estado tecnológico y reproducción (DT-09)

Este repositorio contiene el **paquete científico R** y el código de la
**aplicación web Shiny** en `deployment/shiny/`. Se ha reconstruido la carpeta
publicable a partir del archivo fuente `DermApp.zip`, incorporando los ajustes
DT-06 y DT-08. **No equivale a un commit extraído del proyecto local DT-06**.

Los modelos RDS **no están distribuidos** aquí. Para una prueba local sobre
modelos ya autorizados, consulte `repository_docs/USO_EN_RSTUDIO.md`.
No suba fotografías de pacientes, reportes individuales ni credenciales.

El paquete se declara versión `0.1.0` en `DESCRIPTION`. Los números de modelo
v0.2.1 y política v0.2.4, y la aplicación v0.2.6(.1), corresponden a
componentes distintos, no a la versión del paquete R.

Consulte `repository_docs/BASELINE_TECNOLOGICA.md` y
`repository_docs/CONTROL_PUBLICACION.md` para evidencia y restricciones.
