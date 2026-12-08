# Competencia 2 - Mapa de experimentos

Written for: integrantes del grupo DMEyF que corren y revisan los experimentos de la Competencia 2.

## 1. Numeración de experimentos

| Exp | Tipo | Feature / descripción | Equivalente sin walk-forward |
|---|---|---|---|
| Exp_0 | Baseline | Baseline original | - |
| Exp_8 | Baseline | Máximo histórico | - |
| Exp_9 | Baseline | Max3 (máximo de los últimos 3 meses) | - |
| Exp_10 | Baseline | Max6 (máximo de los últimos 6 meses) | - |
| Exp_11 | Baseline | Mínimo histórico | - |
| Exp_12 | Baseline | Min3 (mínimo de los últimos 3 meses) | - |
| Exp_13 | Baseline | Min6 (mínimo de los últimos 6 meses) | - |
| Exp_23 | - | Eliminación de meses (se abrirán otros exp) | - |
| Exp_24 | Baseline | Estadística clásica: intervalo de predicción t-Student por variable y cliente, acumulado sin el mes actual (media, límite inferior y superior) | - |
| Exp_25 | Baseline | Sin restricción de undersampling: se elimina la temporalidad, máximo 3 filas por cliente, con media e IC; binarización de continua y baja | - |
| Exp_26 | Baseline | Estadística bayesiana: media histórica encogida hacia el promedio poblacional del mes (τ² y σ² estimados de los datos) | - |
| Exp_27 | Baseline | Min9 (mínimo de los últimos 9 meses) | - |
| Exp_28 | Baseline | Min12 (mínimo de los últimos 12 meses) | - |
| Exp_29 | Baseline | Evolución del percentil poblacional (percentil del cliente dentro de su mes, comparado con su historia) | - |
| Exp_30 | Baseline | Volatilidad del percentil poblacional (desvío estándar de la serie de percentiles del cliente) | - |
| Exp_31 | Baseline | Coeficiente de variación histórico (desvío / media, acumulado hasta el mes anterior) | - |
| Exp_32 | Baseline | Máximo histórico, walk-forward | Exp_8 |
| Exp_33 | Baseline | Max3, walk-forward | Exp_9 |
| Exp_34 | Baseline | Max6, walk-forward | Exp_10 |
| Exp_35 | Baseline | Mínimo histórico, walk-forward | Exp_11 |
| Exp_36 | Baseline | Min3, walk-forward | Exp_12 |
| Exp_37 | Baseline | Min6, walk-forward | Exp_13 |
| Exp_38 | Baseline | Estadística clásica (intervalo t-Student), walk-forward | Exp_24 |
| Exp_39 | Baseline | Estadística bayesiana (shrinkage), walk-forward | Exp_26 |
| Exp_40 | Baseline | Min9, walk-forward | Exp_27 |
| Exp_41 | Baseline | Min12, walk-forward | Exp_28 |
| Exp_42 | Baseline | Evolución del percentil poblacional, walk-forward | Exp_29 |
| Exp_43 | Baseline | Volatilidad del percentil poblacional, walk-forward | Exp_30 |
| Exp_44 | Baseline | Coeficiente de variación histórico, walk-forward | Exp_31 |

Exp_32 a Exp_44 son las versiones walk-forward de Exp_8 a Exp_31 (numeración salteada, según la tabla del grupo). Los resultados de esas corridas están en `Experimentos_Colaborativos\Resultados_Otros_Experimentos\Walk_Forward\Exp_<n>\`.

## 2. Protocolo walk-forward (Exp_32 a Exp_44)

Cuatro folds. Cada fold entrena con una ventana fija de 24 meses, deja un mes de gap sin usar y predice un mes de test. La ventana se desplaza un mes por fold.

| Fold | Train | Gap (no entra) | Test | Columnas (Exp_32 a 44 salvo Exp_38) |
|---|---|---|---|---|
| 1 | 201902 - 202101 | 202102 | 202103 | 914 |
| 2 | 201903 - 202102 | 202103 | 202104 | 914 |
| 3 | 201904 - 202103 | 202104 | 202105 | 914 |
| 4 | 201905 - 202104 | 202105 | 202106 | 914 |

Hiperparámetros fijos por fold (idénticos en todos los experimentos y en el baseline walk-forward, `Exp_Baseline_WF`):

| Fold | num_iterations | num_leaves | min_sum_hessian_in_leaf |
|---|---|---|---|
| 1 | 3660 | 1962 | 0.0472 |
| 2 | 3880 | 1789 | 0.0179 |
| 3 | 3361 | 972 | 0.0101 |
| 4 | 3894 | 2045 | 0.0976 |

No hay bayesian optimization dentro de cada fold: los hiperparámetros se toman de la tabla anterior.

Salidas por fold: `resumen.csv` (AUC en test, ganancia máxima, envíos en el máximo) y `resumen_walkforward.csv` agregado por experimento.

## 3. Puntos abiertos

1. **Exp_24 y Exp_25 aparecen dos veces en la tabla** con significados distintos (placeholder "tipos de training" / "evaluación y ensamble" y luego el experimento). Se usa el significado experimental.
2. **Exp_43 cita "(exp_29)"** para la serie de percentiles. En la numeración walk-forward, la serie de percentiles es Exp_42; la referencia quedó con la numeración vieja.
3. **Exp_38 incompleto en Walk_Forward**: no hay carpeta `Exp_38` con folds 1 y 2. Los folds 3 y 4 están en `Exp_38_retry_folds34` con 1176 columnas, no 914, así que no son directamente comparables con el resto.
4. **Parámetros LightGBM**: learning_rate 0.005, feature_fraction 0.50, feature_fraction_bynode 0.20, max_bin 31 y resto de `lgbm$fijos` se toman de `config.yaml`. Undersampling 0.10 (de `config.yaml`). Las 6 semillas del semillerio por fold salen de los logs de `Walk_Forward`.
5. **Script original del walk-forward no encontrado**: `Compe_2_Final\Nuevas_Corridas\run_wfrare.R` es el baseline de split único. Los scripts `Exp_<n>_VM.R` de Exp_32 a Exp_44 son una reconstrucción a partir del protocolo de los logs; no se pudieron correr (R no está instalado localmente) y no se verificó que reproduzcan los números de `Walk_Forward`.
6. **Columnas**: los logs reportan 914 columnas. No se verificó que el conteo de la reconstrucción coincida. Se incluyen `numero_de_cliente` y `foto_mes` como features, como en `run_wfrare.R`.
7. **Bayesiana (Exp_39)**: τ² y σ² se estiman con todos los meses disponibles, no solo con el train de cada fold. Esto filtra información del test a la estimación del shrinkage; conviene corregirlo antes de comparar con Exp_26.
8. **Ganancia**: la ganancia máxima se calcula con suavizado de ventana 1001, como en `run_wfrare.R`. No se confirmó que sea el mismo criterio que usaron los resultados de `Walk_Forward`.

## 4. Archivos

- `Exp_<n>.ipynb` y `Exp_<n>_VM.R` para Exp_32 a Exp_44: generados con el protocolo de 4 folds. Sin ejecutar.
- `config.yaml`, `lane_comp2.sh`, `lane_comp2_batch2.sh`, `preflight.sh`: configuración y lanzadores existentes.
- `BO_log.txt`, `data_quality_correcciones.csv`: logs existentes.
