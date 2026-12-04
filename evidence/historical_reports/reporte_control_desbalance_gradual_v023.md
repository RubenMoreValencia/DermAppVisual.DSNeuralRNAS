# DermAppVisual.DSNeuralRNAS v0.2.3

## Control gradual de desbalance malignant

Esta version compara tres politicas internas DSNeuralRNAS: sensible, balanceada y estricta. La finalidad es reducir falsos positivos malignant aceptados sin eliminar por completo la sensibilidad hacia malignant.

## Comparativo en test
```
                           politica n_total n_aceptadas n_frontera cobertura_aceptadas proporcion_frontera
      balanceada_base_completa_v021    2467        1841        626           0.7462505           0.2537495
   desbalance_gradual_sensible_v023    2467        1841        626           0.7462505           0.2537495
 desbalance_gradual_balanceado_v023    2467        1565        902           0.6343737           0.3656263
   desbalance_gradual_estricto_v023    2467        1390       1077           0.5634374           0.4365626
 n_errores_aceptados accuracy_aceptadas n_fp_malignant_total n_fp_malignant_aceptados
                 332          0.8196632                  533                      308
                 332          0.8196632                  533                      308
                 136          0.9130990                  533                      112
                  24          0.9827338                  533                        0
 n_pred_malignant_aceptadas precision_malignant_aceptadas recall_malignant_aceptadas perfil_desbalance
                        452                     0.3185841                  0.8571429              <NA>
                        452                     0.3185841                  0.8571429          sensible
                        176                     0.3636364                  0.7272727        balanceado
                          1                     1.0000000                  0.0400000          estricto
```

## Politicas seleccionadas

### Perfil sensible
```
                      politica n_total n_aceptadas n_frontera cobertura_aceptadas proporcion_frontera
 prob_0.56_margen_0.16_apoyo_1    9812        7724       2088           0.7871993           0.2128007
 n_errores_aceptados accuracy_aceptadas n_fp_malignant_total n_fp_malignant_aceptados
                1158          0.8500777                 1788                     1049
 n_pred_malignant_aceptadas precision_malignant_aceptadas recall_malignant_aceptadas umbral_prob_malignant
                       1606                     0.3468244                  0.8363363                  0.56
 umbral_margen_malignant min_apoyo_fuerte_malignant f1_malignant_aceptadas score_gradual
                    0.16                          1              0.4903169     0.7062515
                   seleccion_observacion perfil_desbalance
 cumple_restricciones_graduales_sensible          sensible
```

### Perfil balanceado
```
                      politica n_total n_aceptadas n_frontera cobertura_aceptadas proporcion_frontera
 prob_0.56_margen_0.26_apoyo_1    9812        6699       3113           0.6827354           0.3172646
 n_errores_aceptados accuracy_aceptadas n_fp_malignant_total n_fp_malignant_aceptados
                 436          0.9349157                 1788                      327
 n_pred_malignant_aceptadas precision_malignant_aceptadas recall_malignant_aceptadas umbral_prob_malignant
                        581                     0.4371773                  0.6997245                  0.56
 umbral_margen_malignant min_apoyo_fuerte_malignant f1_malignant_aceptadas score_gradual
                    0.26                          1              0.5381356     0.6797419
                     seleccion_observacion perfil_desbalance
 cumple_restricciones_graduales_balanceado        balanceado
```

### Perfil estricto
```
                     politica n_total n_aceptadas n_frontera cobertura_aceptadas proporcion_frontera
 prob_0.7_margen_0.16_apoyo_1    9812        6138       3674           0.6255605           0.3744395
 n_errores_aceptados accuracy_aceptadas n_fp_malignant_total n_fp_malignant_aceptados
                 114          0.9814272                 1788                        5
 n_pred_malignant_aceptadas precision_malignant_aceptadas recall_malignant_aceptadas umbral_prob_malignant
                         20                          0.75                  0.1209677                   0.7
 umbral_margen_malignant min_apoyo_fuerte_malignant f1_malignant_aceptadas score_gradual
                    0.16                          1              0.2083333     0.6910435
                   seleccion_observacion perfil_desbalance
 cumple_restricciones_graduales_estricto          estricto
```

## Lectura metodologica

El perfil sensible prioriza recall malignant en aceptadas; el balanceado busca compromiso entre precision, recall y cobertura; el estricto prioriza precision y seguridad de la zona aceptada.
