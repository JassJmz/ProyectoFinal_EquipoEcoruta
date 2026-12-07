# Proyecto Integrador, Entrega Final: EcoRuta Alert

Estadística Aplicada al Análisis de Datos de Sistemas Electrónicos (ING-2603), TecNM.
Equipo EcoRuta: Bryan E. Barboza Carrillo, Jassiel O. Jiménez Ochoa, Tania E. Serrano Hernández.

Análisis completo del ciclo de vida de los datos del prototipo **ESP32-S3 + GPS u-blox NEO-6M**
(receptor estático, dos sesiones de captura real):

| Bloque | Unidad | Contenido |
|---|---|---|
| 1 | U1 | Ficha de trazabilidad, limpieza, resumen estadístico, outliers (Tukey), QQ-plots y Shapiro-Wilk |
| 2 | U2 | IC 95 %, t de una muestra, t de Welch, ANOVA, Shapiro-Wilk, Levene, η² |
| 3 | U3 | Partición train/test por bloques, regresión múltiple vs. Random Forest vs. Gradient Boosting, RMSE/MAE/R²/AUC, importancia de variables |
| — | — | Propuesta de optimización: umbral de alerta, margen de geocerca, reducción de variables |

## Estructura

```
ProyectoFinal_EquipoEcoruta/
├── Proyecto_Final_EquipoEcoruta.R    # script único y reproducible (set.seed(2026))
├── ProyectoFinal_EquipoEcoruta.Rproj
├── data/
│   ├── raw/                          # capturas originales sin modificar
│   └── processed/                    # épocas depuradas, bloques de 60 s, dataset de modelado
├── resultados/                       # tablas CSV de cada bloque + salida_consola.txt
├── figuras/                          # fig01 a fig12 (ggplot2)
└── reporte/                          # reporte final (LaTeX/XeLaTeX y PDF)
```

## Cómo reproducir

1. Instalar R (≥ 4.3) y los paquetes:
   ```r
   install.packages(c("ggplot2", "randomForest", "gbm", "pROC"))
   ```
2. Abrir `ProyectoFinal_EquipoEcoruta.Rproj` en RStudio y ejecutar el script con **Source**,
   o desde terminal:
   ```bash
   Rscript Proyecto_Final_EquipoEcoruta.R
   ```
   Tarda unos 15 s y regenera `data/processed/`, `resultados/` y `figuras/`.
3. Recompilar el reporte (opcional): `cd reporte && xelatex Proyecto_Final_EquipoEcoruta.tex` (dos veces).

## Resultados clave

- CEP medio: 0.83 m (sesión A) y 4.22 m (sesión B); B supera el CEP del fabricante (2.5 m), p < 0.001.
- Modelo ganador: **Random Forest**. En prueba: RMSE = 1.12 m, MAE = 0.82 m, R² = 0.71, AUC = 0.96.
- Recomendación: marcar la lectura como no confiable si se aleja más de 1.4 m de la media acumulada;
  margen de geocerca ≥ 9 m.

Repositorio: https://github.com/JassJmz/ProyectoFinal_EquipoEcoruta
