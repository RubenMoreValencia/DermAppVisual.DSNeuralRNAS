# DermAppVisual.DSNeuralRNAS v0.2.4

## Modelo operativo

Modelo visual exploratorio basado en matriz de coherencia visual multirrepresentacional.

- Base de trabajo: DERM12345 derivada a PNG 128 x 128.
- Train: 9812 imagenes.
- Test: 2467 imagenes.
- Familias visuales: color, forma, borde, textura y contraste.
- Politica operativa seleccionada: desbalance gradual balanceado.

## Resultados test operativo

- Decision aceptada: 1565 casos.
- Frontera de revision: 902 casos.
- Accuracy en decisiones aceptadas: 0.9131.
- Errores aceptados: 136.
- Falsos positivos malignant aceptados: 112.
- Precision malignant aceptadas: 0.3636.
- Recall malignant aceptadas: 0.7273.

## Alcance

La aplicacion realiza una revision computacional exploratoria. No constituye diagnostico clinico ni reemplaza evaluacion medica especializada. La salida frontera_revision indica que el caso debe mantenerse en revision por sensibilidad, margen, conflicto visual o evidencia insufficientemente estable.
