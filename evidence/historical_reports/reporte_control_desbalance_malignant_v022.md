# DermAppVisual.DSNeuralRNAS v0.2.2

## Control DSNeuralRNAS sensible a desbalance

Esta version no cambia el clasificador visual ni incorpora tecnicas externas. Ajusta la politica de aceptacion para decisiones predichas como malignant en la base completa PNG 128x128.

## Politica seleccionada
```
                     politica n_total n_aceptadas n_frontera cobertura_aceptadas proporcion_frontera
 prob_0.7_margen_0.18_apoyo_2    9812        6138       3674           0.6255605           0.3744395
 n_errores_aceptados accuracy_aceptadas n_fp_malignant_total n_fp_malignant_aceptados
                 114          0.9814272                 1788                        5
 n_pred_malignant_aceptadas precision_malignant_aceptadas recall_malignant_aceptadas umbral_prob_malignant
                         20                          0.75                  0.1209677                   0.7
 umbral_margen_malignant min_apoyo_fuerte_malignant score_desbalance           seleccion_observacion
                    0.18                          2        0.7561422 cumple_restricciones_desbalance
```

## Comparativo en test
```
                      politica n_total n_aceptadas n_frontera cobertura_aceptadas proporcion_frontera
 balanceada_base_completa_v021    2467        1841        626           0.7462505           0.2537495
     desbalance_malignant_v022    2467        1390       1077           0.5634374           0.4365626
 n_errores_aceptados accuracy_aceptadas n_fp_malignant_total n_fp_malignant_aceptados
                 332          0.8196632                  533                      308
                  24          0.9827338                  533                        0
 n_pred_malignant_aceptadas precision_malignant_aceptadas recall_malignant_aceptadas
                        452                     0.3185841                  0.8571429
                          1                     1.0000000                  0.0400000
```

## Lectura metodologica

El control de desbalance exige que las decisiones aceptadas hacia malignant tengan probabilidad, margen y apoyo suficiente de familias visuales fuertes. Si la evidencia no es suficiente, la prediccion se conserva, pero el caso se deriva a frontera de revision.
