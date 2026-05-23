# Modelo Predictivo Meteorológico

Proyecto de Machine Learning desarrollado en R para predecir la temperatura media diaria a partir de datos meteorológicos históricos.

## Objetivo

Construir y comparar distintos modelos de regresión para estimar la variable `MeanTemp`, aplicando análisis exploratorio, limpieza de datos, ingeniería de características, PCA, ajuste de hiperparámetros y modelos avanzados.

## Flujo de trabajo

- KDD y análisis exploratorio de datos.
- Limpieza y tratamiento de valores faltantes.
- Análisis temporal y correlaciones.
- Aplicación de PCA.
- Entrenamiento de modelos base.
- Ingeniería de características.
- Ajuste de hiperparámetros.
- Modelos avanzados y ensambles.
- Comparación final mediante RMSE, MAE y R².

## Modelos utilizados

- Regresión Lineal
- Ridge Regression
- Lasso
- Elastic Net
- Support Vector Regression
- KNN
- Random Forest
- XGBoost
- GBM
- Ensambles

## Resultados

Los mejores resultados se obtuvieron con modelos avanzados y ensambles, destacando RF + XGBoost + GBM y XGBoost con ingeniería de características.

## Tecnologías

- R
- RStudio
- Machine Learning
- PCA
- Feature Engineering
- Random Forest
- XGBoost
- GBM
