# Publicacion en shinyapps.io.
# Antes de ejecutar: configurar rsconnect::setAccountInfo() con token y secret.

if (!requireNamespace("rsconnect", quietly = TRUE)) {
  install.packages("rsconnect")
}

rsconnect::deployApp(
  appDir = ".",
  appName = "DermAppVisualDSNeuralRNAS",
  forceUpdate = TRUE
)
