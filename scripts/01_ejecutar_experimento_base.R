# Experimento base sintético DermAppVisual.DSNeuralRNAS
# Este script verifica el flujo sin requerir todavía la descarga completa de DERM12345.

set.seed(123)
dir.create("outputs/matrices", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/metricas", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/frontera", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/adtr", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/reportes", recursive = TRUE, showWarnings = FALSE)

n <- 80
matriz_visual <- data.frame(
  id_imagen = paste0("demo_", seq_len(n)),
  ruta = NA_character_,
  label = NA_character_,
  clase_binaria = rep(c("benign", "malignant"), each = n / 2),
  split = rep(c("train", "test"), length.out = n),
  rgb_r_media = c(rnorm(n / 2, 0.45, 0.07), rnorm(n / 2, 0.58, 0.08)),
  rgb_g_media = c(rnorm(n / 2, 0.39, 0.06), rnorm(n / 2, 0.35, 0.07)),
  rgb_b_media = c(rnorm(n / 2, 0.32, 0.05), rnorm(n / 2, 0.28, 0.06)),
  brillo_media = c(rnorm(n / 2, 0.39, 0.05), rnorm(n / 2, 0.43, 0.06)),
  contraste_brillo = c(rnorm(n / 2, 0.25, 0.04), rnorm(n / 2, 0.38, 0.05)),
  saturacion_media = c(rnorm(n / 2, 0.30, 0.05), rnorm(n / 2, 0.46, 0.07)),
  asimetria_izq_der = c(rnorm(n / 2, 0.05, 0.02), rnorm(n / 2, 0.11, 0.03))
)

train <- matriz_visual[matriz_visual$split == "train", ]
test <- matriz_visual[matriz_visual$split == "test", ]

coherencia <- construir_coherencia_visual(train)
modelo <- entrenar_centroides_visual(train)
pred <- predecir_centroides_visual(modelo, test)
metricas <- calcular_metricas_binarias(pred)
decisiones <- aplicar_politica_adaptativa_visual(pred, umbral_prob = 0.50, umbral_margen = 0.10)
frontera <- detectar_frontera_revision_visual(decisiones)
adtr <- construir_trazabilidad_adtr_visual(decisiones, test)
reporte <- generar_reporte_tecnico_visual(metricas, decisiones, coherencia)

utils::write.csv(matriz_visual, "outputs/matrices/matriz_visual_demo.csv", row.names = FALSE)
utils::write.csv(coherencia, "outputs/matrices/matriz_coherencia_visual_demo.csv", row.names = FALSE)
utils::write.csv(metricas$global, "outputs/metricas/metricas_globales_demo.csv", row.names = FALSE)
utils::write.csv(metricas$por_clase, "outputs/metricas/metricas_por_clase_demo.csv", row.names = FALSE)
utils::write.csv(decisiones, "outputs/frontera/politica_adaptativa_demo.csv", row.names = FALSE)
utils::write.csv(frontera, "outputs/frontera/casos_frontera_demo.csv", row.names = FALSE)
utils::write.csv(adtr, "outputs/adtr/trazabilidad_adtr_demo.csv", row.names = FALSE)

message("Experimento base ejecutado. Reporte: ", reporte)
