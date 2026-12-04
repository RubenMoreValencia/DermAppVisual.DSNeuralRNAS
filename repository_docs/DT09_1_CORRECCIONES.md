# DT-09.1 — Correcciones de publicación

Actualización editorial y de distribución del candidato DT-09, sin cambios en los algoritmos ni en los modelos entrenados.

1. Se actualiza `man/ejecutar_analisis_base_completa_png128.Rd` para documentar el valor predeterminado vigente `Sys.getenv("DERMAPP_PNG128_DIR", unset = "")`. La fuente `R/16_analisis_base_completa_png128.R` ya contenía esta implementación.
2. Se añade `^scripts$` a `.Rbuildignore`. Los scripts continúan en el repositorio GitHub, pero se excluyen del paquete R distribuido.
3. Los metadatos de fecha del ZIP se han establecido en el pasado para que el descompresor no genere archivos con fecha futura respecto de la auditoría de diciembre de 2026.

Antes de publicar, ejecutar desde RStudio `source("repository_docs/VERIFICAR_DT09_1.R")` y comprobar `0 errors | 0 warnings | 0 notes`. El código de aplicación Shiny y los RDS históricos no se modifican en DT-09.1. No publicar modelos o información de pacientes sin autorización.
