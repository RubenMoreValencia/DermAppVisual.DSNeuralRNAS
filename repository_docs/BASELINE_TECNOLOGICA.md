# Línea base tecnológica — DermAppVisual.DSNeuralRNAS

**Corte de consolidación:** 4 de diciembre de 2026. Este documento no afirma
que el software se haya publicado en esa fecha.

## Evidencia examinada

- Fuente de procedencia: archivo original `DermApp.zip` facilitado en el proyecto.
- DT-01: inventario, documentos Markdown, sintaxis y cronología.
- DT-02: pruebas `testthat` con 32 casos y cero fallos.
- DT-04/05: `R CMD check` OK en copias corregidas.
- DT-06: candidato R construido/comprobado, `R CMD check` Status OK.
- DT-07: carga de modelos base y operativo, predicción sobre PNG sintético y construcción de `shiny.appobj`.
- DT-08: capturas de prueba interactiva y ajuste editorial del reporte de revisión individual.

**Límite:** la presente carpeta se reconstruyó aquí desde el ZIP fuente y no
se ha ejecutado `R CMD check` en este contenedor, que no dispone de R; deberá
validarse esta carpeta exacta antes de publicarse con GitHub Desktop.

## Versionado separado

| Componente | Versión documental |
|---|---|
| Paquete R DESCRIPTION | 0.1.0 |
| Modelo base completo PNG128 | v0.2.1 |
| Política operativa | v0.2.4 |
| Aplicación de despliegue | v0.2.6 / corrección v0.2.6.1 |

Las fechas internas de reportes no equivalen automáticamente a publicaciones
externas. Consulte `evidence/CRONOLOGIA_INDICIOS_MD.csv` y contraste cualquier
afirmación de publicación con un enlace verificable o versión etiquetada.

## Alcance científico

Arquitectura visual exploratoria con cinco familias: color, forma, borde,
textura y contraste. Clases binarias `benign` / `malignant`, con estado operativo
separado `decision_aceptada` / `frontera_revision`. Ninguna salida es diagnóstico.

Resultados históricos documentados (no reejecutados en esta preparación):
train 9 812; test 2 467; accuracy global 76,21 %; macro-F1 61,52 %;
1 565 casos aceptados (cobertura 63,44 %) con accuracy 91,31 %;
902 casos en frontera. Su interpretación exige conservar denominadores,
particiones, política y referencias originales.

DERM12345: Yilmaz et al., *Scientific Data* (2024),
https://doi.org/10.1038/s41597-024-04104-3.
Datos originales: https://doi.org/10.7910/DVN/DAXZ7P.

## Linaje DSNeuralRNAS / vMAR

El proyecto forma parte del ecosistema conceptual DSNeuralRNAS. vMAR.Image y
vMAR.Prototypes pueden citarse como desarrollos o extensiones relacionados,
pero **no son dependencias ejecutables verificadas de este paquete**.
La integración debe documentarse solo cuando se implemente y pruebe.
