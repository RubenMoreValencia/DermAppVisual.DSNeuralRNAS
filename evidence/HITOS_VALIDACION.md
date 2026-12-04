# Evidencias de pruebas registradas en RStudio

| Hito | Evidencia aportada | Estado registrado |
|---|---|---|
| DT-02 | `testthat` | 32 pruebas PASS, 0 fallos |
| DT-04 | `R CMD check` | Status OK sobre copia corregida |
| DT-05 | `R CMD check`, hashes | OK, 15 RDS con hashes coincidentes |
| DT-06 | `R CMD build`, `R CMD check` | Ambos exit 0, Status OK |
| DT-07 | Proceso R aislado | carga modelos PASS, predicción sintética PASS, objeto Shiny PASS |
| DT-08 | Capturas del navegador | flujo interactivo comprobado, corrección editorial creada en copia |

Los registros detallados y modelos se conservan en el expediente privado local.
Este ZIP **no es la misma carpeta exacta** ejecutada en DT-06: requiere
validación RStudio de esta versión antes de publicación definitiva.
