# Consolidacion DermAppVisual.DSNeuralRNAS v0.2.0

## Alcance
DermAppVisual.DSNeuralRNAS se consolida como un modelo exploratorio computacional no clinico. Su objetivo no es emitir diagnostico medico, sino organizar evidencias visuales, coherencia multirrepresentacional, politica adaptativa y frontera de revision.

## Base operativa
La base de trabajo recomendada es la version derivada PNG 128x128, conservando los JPEG originales como fuente primaria. Esta decision mejora la reproducibilidad y reduce el costo computacional del flujo local.

## Representaciones visuales DSNeuralRNAS
El modelo integra familias visuales internas: color, forma, borde, textura y contraste. Cada familia aporta una evidencia parcial que se integra mediante una matriz de coherencia visual.

## Pesos consolidados por familia visual
  familia_visual      peso
1          color 0.1737429
2          forma 0.2349935
3          borde 0.2508740
4        textura 0.2201401
5      contraste 0.1202494

## Politica prudente seleccionada
  umbral_prob_estable umbral_margen_estable cobertura_aceptadas n_errores_aceptados accuracy_aceptadas
1                0.62                  0.16           0.4233333                  32          0.8740157
  score_prudente          seleccion_observacion
1       0.738811 cumple_restricciones_prudentes

## Politica balanceada alternativa
  umbral_prob_estable umbral_margen_estable cobertura_aceptadas n_errores_aceptados accuracy_aceptadas
1                0.56                  0.16           0.6816667                  64          0.8435208
  score_prudente            seleccion_observacion
1      0.7949645 cumple_restricciones_balanceadas

## Comparativo de politicas en test
              politica n_total n_aceptadas n_frontera cobertura_aceptadas proporcion_frontera
1           controlada     532         432        100           0.8120301           0.1879699
2 balanceada_calibrada     532         372        160           0.6992481           0.3007519
3   prudente_calibrada     532         220        312           0.4135338           0.5864662
  n_errores_aceptados n_errores_frontera accuracy_aceptadas accuracy_frontera
1                  84                 46          0.8055556         0.5400000
2                  64                 66          0.8279570         0.5875000
3                  29                101          0.8681818         0.6762821

## Lectura metodologica
La politica controlada acepta mas casos, pero mantiene mayor numero de errores aceptados. La politica prudente calibrada reduce los errores aceptados y eleva la confiabilidad de la zona de decision aceptada, a costa de aumentar la frontera de revision. La politica balanceada queda como alternativa operativa cuando se necesite mayor cobertura con prudencia moderada.

## Decision de consolidacion
La version 0.2.0 conserva como objeto principal el modelo de coherencia visual calibrado. El resultado central no es solo una clase predicha, sino una decision trazable: representaciones visuales, pesos, coherencia, estabilidad, politica y frontera.

## Advertencia de uso
Este modelo tiene alcance academico, exploratorio y computacional. No debe usarse como diagnostico clinico ni sustituir la evaluacion de profesionales de salud.
