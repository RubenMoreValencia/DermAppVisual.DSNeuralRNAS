# Uso en RStudio y GitHub Desktop

1. Extraiga la carpeta `DermAppVisual.DSNeuralRNAS` y abra su archivo `.Rproj`.
2. En RStudio, ejecute `devtools::test()` y `devtools::check(document = FALSE)`
   (instale `devtools`, `testthat`, `roxygen2`, `shiny`, `png`, `jpeg` si faltan).
3. Los modelos **no están en el ZIP**. Para probar la aplicación en local, use
   un repositorio privado/local con copias de los dos RDS autorizados:

```r
raiz <- getwd()  # Debe apuntar a DermAppVisual.DSNeuralRNAS
origen <- Sys.getenv("DERMAPP_ORIGINAL_PROJECT", unset = "")
stopifnot(nzchar(origen), dir.exists(origen))
destino <- file.path(raiz, "deployment", "shiny", "modelos")
dir.create(destino, recursive = TRUE, showWarnings = FALSE)
nombres <- c(
  "modelo_dermappvisual_base_completa_png128_v021.rds",
  "modelo_dermappvisual_operativo_desbalance_v024.rds"
)
for (n in nombres) {
  a <- file.path(origen, "inst", "DermAppVisual_shiny_deploy_v026", "modelos", n)
  b <- file.path(destino, n)
  stopifnot(file.exists(a))
  if (!file.exists(b)) stopifnot(file.copy(a, b))
  stopifnot(unname(tools::md5sum(a)) == unname(tools::md5sum(b)))
}
shiny::runApp(file.path(raiz, "deployment", "shiny"), launch.browser = TRUE)
```

4. `modelos/*.rds` queda excluido por `.gitignore`: compruébelo también en
   la pestaña **Changes** de GitHub Desktop antes de crear una confirmación.
5. No suba la carpeta privada de DT-07/DT-08, las carpetas `outputs_app`,
   `rsconnect` ni archivos de pacientes.
6. En GitHub Desktop: File → Add Local Repository → Choose (carpeta raíz).
   Si aún no existe un repositorio, elija crear uno aquí y revise sus cambios
   antes de Publish Repository. Publique primero como **Private**.

Para los scripts históricos de entrenamiento que recibieron rutas absolutas,
configure primero `DERMAPP_DERM12345_DIR` y `DERMAPP_PNG128_DIR` mediante
`Sys.setenv()` en su sesión local. No se distribuyen imágenes originales.
