# DermAppVisual.DSNeuralRNAS v0.2.4

## Consolidacion operativa post-desbalance

Perfil operativo seleccionado: **balanceado**.

## Politica operativa
```
                           politica n_total n_aceptadas n_frontera cobertura_aceptadas proporcion_frontera
 desbalance_gradual_balanceado_v023    2467        1565        902           0.6343737           0.3656263
 n_errores_aceptados accuracy_aceptadas n_fp_malignant_total n_fp_malignant_aceptados
                 136           0.913099                  533                      112
 n_pred_malignant_aceptadas precision_malignant_aceptadas recall_malignant_aceptadas perfil_desbalance
                        176                     0.3636364                  0.7272727        balanceado
 f1_malignant_aceptadas tasa_fp_malignant_aceptados score_operativo_ds             seleccion_operativa
              0.4848485                  0.04539927          0.7015648 cumple_restricciones_operativas
```

## Comparativo con score operativo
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
 f1_malignant_aceptadas tasa_fp_malignant_aceptados score_operativo_ds
             0.46451613                  0.12484799          0.7133608
             0.46451613                  0.12484799          0.7133608
             0.48484848                  0.04539927          0.7015648
             0.07692308                  0.00000000          0.6251999
```

## Matriz de confusion del perfil operativo
```
           
            benign malignant
  benign      1702       533
  malignant     54       178
```

## Zonas de decision
```

decision_aceptada frontera_revision 
             1565               902 
```

## Lectura metodologica

Perfil operativo seleccionado para base completa PNG128. La seleccion prioriza exactitud en aceptadas, cobertura y control de falsos positivos malignant, sin eliminar totalmente la sensibilidad hacia malignant.

El perfil operativo no cambia la clase predicha por el modelo de coherencia visual. Solo decide si una prediccion debe quedar aceptada o pasar a frontera de revision cuando la evidencia malignant no es suficientemente estable.
