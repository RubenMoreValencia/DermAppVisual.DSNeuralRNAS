# Calibracion DermAppVisual.DSNeuralRNAS por coherencia visual critica
# Requiere base PNG128 creada previamente. La calibracion usa las predicciones
# de entrenamiento para elegir umbrales y luego aplica la politica seleccionada
# sobre test. No incorpora tecnicas externas: solo calibra la frontera DSNeuralRNAS.

ruta_base_derm12345_png128 <- Sys.getenv("DERMAPP_PNG128_DIR", unset = "")

resultado_coherencia <- entrenar_derm12345_coherencia_visual(
  ruta_base = ruta_base_derm12345_png128,
  salida_dir = "outputs",
  modo_rapido = TRUE,
  n_por_clase_rapido = 300,
  grilla_bloques = 4,
  tamano_trabajo = NULL,
  ponderar_familias = TRUE,
  metodo_ponderacion = "macro_f1",
  potencia_ponderacion = 2,
  peso_min_familia = 0.05,
  usar_prior_visual = TRUE,
  prior_familias = c(
    color = 0.18,
    forma = 0.22,
    borde = 0.24,
    textura = 0.22,
    contraste = 0.14
  ),
  potencia_prior = 1,
  umbral_prob = 0.55,
  umbral_margen = 0.10,
  umbral_acuerdo = 0.60,
  politica_controlada = TRUE,
  politica_critica = FALSE,
  balance_minimo = 2,
  semilla = 123
)

message(format(Sys.time(), "%H:%M:%S"), " | Calibrando umbrales de coherencia critica sobre train...")
calibracion_train <- calibrar_umbral_coherencia_visual_critica(
  resultado_coherencia$pred_train,
  grilla_prob_estable = seq(0.56, 0.68, by = 0.02),
  grilla_margen_estable = seq(0.16, 0.30, by = 0.02),
  umbral_prob = 0.55,
  umbral_margen = 0.10,
  umbral_acuerdo = 0.60,
  balance_minimo = 2,
  usar_regla_critica_o = TRUE
)

politica_seleccionada <- seleccionar_politica_coherencia_critica(
  calibracion_train,
  accuracy_min_aceptadas = 0.85,
  cobertura_min_aceptadas = 0.30,
  frontera_max = 0.70,
  criterio = "prudente"
)

message(format(Sys.time(), "%H:%M:%S"), " | Politica seleccionada:")
print(politica_seleccionada[, c(
  "umbral_prob_estable",
  "umbral_margen_estable",
  "accuracy_aceptadas",
  "cobertura_aceptadas",
  "n_errores_aceptados",
  "score_prudente",
  "seleccion_observacion"
)])

message(format(Sys.time(), "%H:%M:%S"), " | Aplicando politica calibrada sobre test...")
decision_test_calibrada <- aplicar_politica_coherencia_visual_calibrada(
  resultado_coherencia$pred_test,
  politica_seleccionada,
  umbral_prob = 0.55,
  umbral_margen = 0.10,
  umbral_acuerdo = 0.60,
  balance_minimo = 2,
  usar_regla_critica_o = TRUE
)

resumen_test_calibrado <- resumir_control_errores_coherencia(decision_test_calibrada)
resumen_test_calibrado_df <- data.frame(
  n_total = resumen_test_calibrado$n_total,
  n_aceptadas = resumen_test_calibrado$n_aceptadas,
  n_frontera = resumen_test_calibrado$n_frontera,
  n_errores_aceptados = resumen_test_calibrado$n_errores_aceptados,
  n_errores_frontera = resumen_test_calibrado$n_errores_frontera,
  accuracy_aceptadas = resumen_test_calibrado$accuracy_aceptadas,
  accuracy_frontera = resumen_test_calibrado$accuracy_frontera
)

utils::write.csv(calibracion_train, "outputs/frontera/calibracion_umbral_coherencia_train.csv", row.names = FALSE)
utils::write.csv(politica_seleccionada, "outputs/frontera/politica_coherencia_critica_seleccionada.csv", row.names = FALSE)
utils::write.csv(decision_test_calibrada, "outputs/frontera/politica_coherencia_visual_test_calibrada.csv", row.names = FALSE)
utils::write.csv(resumen_test_calibrado_df, "outputs/frontera/resumen_control_errores_test_calibrado.csv", row.names = FALSE)

message(format(Sys.time(), "%H:%M:%S"), " | Resumen test calibrado:")
print(resumen_test_calibrado_df)
message(format(Sys.time(), "%H:%M:%S"), " | Zonas calibradas test:")
print(table(decision_test_calibrada$zona_decision))
message(format(Sys.time(), "%H:%M:%S"), " | Subtipos calibrados test:")
print(table(decision_test_calibrada$subtipo_coherencia_visual, decision_test_calibrada$zona_decision))

resultado_calibracion <- list(
  resultado_coherencia = resultado_coherencia,
  calibracion_train = calibracion_train,
  politica_seleccionada = politica_seleccionada,
  decision_test_calibrada = decision_test_calibrada,
  resumen_test_calibrado = resumen_test_calibrado,
  resumen_test_calibrado_df = resumen_test_calibrado_df
)
