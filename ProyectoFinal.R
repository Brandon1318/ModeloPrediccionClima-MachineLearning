n.trees = c(100, 200, 300),
interaction.depth = c(2, 4, 6),
shrinkage = c(0.05, 0.1),
n.minobsinnode = 10
)
modelo_gbm <- train(
MeanTemp ~ .,
data = train_gbm,
method = "gbm",
trControl = trainControl(method = "cv", number = 5),
tuneGrid = grid_gbm,
verbose = FALSE
)
# Mejores parámetros
print(modelo_gbm$bestTune)
# Gráfica del ajuste
plot(modelo_gbm)
graphics.off()
exists("modelo_gbm")
print(modelo_gbm$bestTune)
pred_gbm <- predict(modelo_gbm, newdata = test_gbm)
res_gbm <- evaluar_modelo("GBM — FE", y_te, pred_gbm)
resultados <- rbind(resultados, res_gbm)
print(resultados)
save.image("proyecto_clima_post_gbm.RData")
graphics.off()
plot(modelo_gbm)
# COMPARACIÓN FINAL DE TODOS LOS MODELOS
# Eliminamos modelos duplicados y ordenamos por RMSE
resultados_final <- resultados %>%
distinct(Modelo, .keep_all = TRUE) %>%
arrange(RMSE)
print(resultados_final)
# Gráfico comparativo RMSE
ggplot(resultados_final, aes(x = reorder(Modelo, RMSE), y = RMSE, fill = RMSE)) +
geom_col(alpha = 0.85) +
coord_flip() +
scale_fill_gradient(low = "#4CAF50", high = "#F44336") +
labs(title = "Comparación Final — RMSE (menor es mejor)",
x = "Modelo", y = "RMSE") +
theme_minimal()
# Gráfico comparativo R²
ggplot(resultados_final, aes(x = reorder(Modelo, R2), y = R2, fill = R2)) +
geom_col(alpha = 0.85) +
coord_flip() +
scale_fill_gradient(low = "#F44336", high = "#4CAF50") +
labs(title = "Comparación Final — R² (mayor es mejor)",
x = "Modelo", y = "R²") +
theme_minimal()
# Real vs Predicho — Mejor modelo
# Según la tabla actual, el mejor modelo por RMSE es XGBoost — FE
df_final <- data.frame(
Real = y_test_xgb,
Predicho = pred_xgb
)
ggplot(df_final, aes(x = Real, y = Predicho)) +
geom_point(alpha = 0.2, color = "#2196F3") +
geom_abline(slope = 1, intercept = 0, color = "red", linetype = "dashed") +
labs(title = "Mejor Modelo — Real vs Predicho",
x = "Temperatura Real (°C)",
y = "Temperatura Predicha (°C)") +
theme_minimal()
# Guardar tabla final y entorno
write.csv(resultados_final, "resultados_finales_modelos.csv", row.names = FALSE)
save.image("proyecto_clima_final.RData")
list.files()
file.exists("ProyectoFinal.R")
file.info("ProyectoFinal.R")$mtime
load("proyecto_clima_final.RData")
exists("resultados")
exists("resultados_final")
exists("pred_rf")
exists("pred_xgb")
exists("y_test_xgb")
exists("evaluar_modelo")
print(resultados_final)
save.image("proyecto_clima_respaldo_antes_cambios.RData")
load("proyecto_clima_final.RData")
exists("pred_rf")
exists("pred_xgb")
exists("y_test_xgb")
exists("evaluar_modelo")
print(resultados_final)
ENSAMBLE RANDOM FOREST + XGBOOST
ENSAMBLE RANDOM FOREST CON XGBOOST
# ============================================================
# ENSAMBLE RANDOM FOREST CON XGBOOST
# ============================================================
n_ens <- min(length(pred_rf), length(pred_xgb), length(y_te))
pred_rf_ens  <- pred_rf[1:n_ens]
pred_xgb_ens <- pred_xgb[1:n_ens]
y_ens        <- y_te[1:n_ens]
pred_ens_rf_xgb <- (pred_rf_ens + pred_xgb_ens) / 2
res_ens_rf_xgb <- evaluar_modelo(
"Ensamble RF + XGBoost",
y_ens,
pred_ens_rf_xgb
)
library(Metrics)
res_ens_rf_xgb <- evaluar_modelo(
"Ensamble RF + XGBoost",
y_ens,
pred_ens_rf_xgb
)
resultados <- rbind(resultados, res_ens_rf_xgb)
print(res_ens_rf_xgb)
# ============================================================
# ENSAMBLE RANDOM FOREST CON XGBOOST
# ============================================================
n_ens <- min(length(pred_rf), length(pred_xgb), length(y_te))
pred_rf_ens  <- pred_rf[1:n_ens]
pred_xgb_ens <- pred_xgb[1:n_ens]
y_ens        <- y_te[1:n_ens]
pred_ens_rf_xgb <- (pred_rf_ens + pred_xgb_ens) / 2
res_ens_rf_xgb <- evaluar_modelo(
"Ensamble RF + XGBoost",
y_ens,
pred_ens_rf_xgb
)
resultados <- rbind(resultados, res_ens_rf_xgb)
print(res_ens_rf_xgb)
# 3.0.2 ENSAMBLE XGBOOST + GBM
# ============================================================
n_ens <- min(length(pred_xgb), length(pred_gbm), length(y_te))
pred_xgb_ens <- pred_xgb[1:n_ens]
pred_gbm_ens <- pred_gbm[1:n_ens]
y_ens        <- y_te[1:n_ens]
pred_ens_xgb_gbm <- (pred_xgb_ens + pred_gbm_ens) / 2
res_ens_xgb_gbm <- evaluar_modelo(
"Ensamble XGBoost + GBM",
y_ens,
pred_ens_xgb_gbm
)
resultados <- rbind(resultados, res_ens_xgb_gbm)
print(res_ens_xgb_gbm)
# 3.0.3 ENSAMBLE PONDERADO RF + XGBOOST + GBM
# ============================================================
n_ens <- min(length(pred_rf), length(pred_xgb), length(pred_gbm), length(y_te))
pred_rf_ens  <- pred_rf[1:n_ens]
pred_xgb_ens <- pred_xgb[1:n_ens]
pred_gbm_ens <- pred_gbm[1:n_ens]
y_ens        <- y_te[1:n_ens]
# Pesos asignados según desempeño individual:
# XGBoost tuvo el mejor RMSE, por eso recibe mayor peso.
pred_ens_pond <- (0.25 * pred_rf_ens) +
(0.50 * pred_xgb_ens) +
(0.25 * pred_gbm_ens)
res_ens_pond <- evaluar_modelo(
"Ensamble ponderado RF + XGBoost + GBM",
y_ens,
pred_ens_pond
)
resultados <- rbind(resultados, res_ens_pond)
print(res_ens_pond)
resultados_final <- resultados %>%
distinct(Modelo, .keep_all = TRUE) %>%
arrange(RMSE)
exists("df_model")
# PCA EXPLORATORIO PARA RELEVANCIA DE VARIABLES
# Selección de variables predictoras numéricas
df_pca_select <- df_model %>%
select(MaxTemp, MinTemp, Precip, Snowfall, MO, DA, YR, STA) %>%
drop_na()
library(dplyr)
library(caret)
library(FactoMineR)
library(factoextra)
# PCA EXPLORATORIO PARA RELEVANCIA DE VARIABLES
# Selección de variables predictoras numéricas
df_pca_select <- df_model %>%
select(MaxTemp, MinTemp, Precip, Snowfall, MO, DA, YR, STA) %>%
drop_na()
library(tidyr)
library(dplyr)
library(caret)
library(FactoMineR)
library(factoextra)
# PCA EXPLORATORIO PARA RELEVANCIA DE VARIABLES
# Selección de variables predictoras numéricas
df_pca_select <- df_model %>%
select(MaxTemp, MinTemp, Precip, Snowfall, MO, DA, YR, STA) %>%
drop_na()
# Normalización
pre_pca_select <- preProcess(df_pca_select, method = c("center", "scale"))
df_pca_scaled <- predict(pre_pca_select, df_pca_select)
# Aplicar PCA
pca_select <- PCA(df_pca_scaled, graph = FALSE)
# Varianza explicada
fviz_eig(
pca_select,
addlabels = TRUE,
title = "PCA Exploratorio — Varianza Explicada"
)
# Contribución de variables a PC1
fviz_contrib(
pca_select,
choice = "var",
axes = 1,
top = 10,
title = "Contribución de Variables a PC1"
)
# Contribución de variables a PC2
fviz_contrib(
pca_select,
choice = "var",
axes = 2,
top = 10,
title = "Contribución de Variables a PC2"
)
# Mapa de variables
fviz_pca_var(
pca_select,
col.var = "contrib",
gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
repel = TRUE,
title = "PCA Exploratorio — Mapa de Variables"
)
# Tabla de contribución acumulada en PC1 y PC2
contrib_vars <- as.data.frame(pca_select$var$contrib)
contrib_vars$Variable <- rownames(contrib_vars)
contrib_resumen <- contrib_vars %>%
mutate(Contrib_PC1_PC2 = Dim.1 + Dim.2) %>%
arrange(desc(Contrib_PC1_PC2)) %>%
select(Variable, Dim.1, Dim.2, Contrib_PC1_PC2)
print(contrib_resumen)
# ============================================================
# PCA EXPLORATORIO CON TODAS LAS VARIABLES NUMÉRICAS ÚTILES
# ============================================================
library(dplyr)
library(caret)
library(FactoMineR)
library(factoextra)
# Seleccionar todas las variables numéricas, excepto la variable objetivo
df_pca_all <- df_model %>%
select(where(is.numeric)) %>%
select(-MeanTemp) %>%
na.omit()
# Ver qué variables entraron al PCA
names(df_pca_all)
# Normalización
pre_pca_all <- preProcess(df_pca_all, method = c("center", "scale"))
df_pca_all_scaled <- predict(pre_pca_all, df_pca_all)
# Aplicar PCA
pca_all <- PCA(df_pca_all_scaled, graph = FALSE)
# Varianza explicada
fviz_eig(
pca_all,
addlabels = TRUE,
title = "PCA Exploratorio — Varianza Explicada con Variables Numéricas"
)
# Mapa de variables
fviz_pca_var(
pca_all,
col.var = "contrib",
gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
repel = TRUE,
title = "PCA Exploratorio — Mapa de Variables Numéricas"
)
# Contribución de variables a PC1
fviz_contrib(
pca_all,
choice = "var",
axes = 1,
top = 15,
title = "Contribución de Variables a PC1"
)
# Contribución de variables a PC2
fviz_contrib(
pca_all,
choice = "var",
axes = 2,
top = 15,
title = "Contribución de Variables a PC2"
)
# Tabla de contribuciones
contrib_vars_all <- as.data.frame(pca_all$var$contrib)
contrib_vars_all$Variable <- rownames(contrib_vars_all)
contrib_resumen_all <- contrib_vars_all %>%
mutate(Contrib_PC1_PC2 = Dim.1 + Dim.2) %>%
arrange(desc(Contrib_PC1_PC2)) %>%
select(Variable, Dim.1, Dim.2, Contrib_PC1_PC2)
print(contrib_resumen_all)
# MODELO BASE: KNN REGRESSOR
# ============================================================
library(caret)
library(Metrics)
set.seed(42)
# Control de validación cruzada
ctrl_knn <- trainControl(method = "cv", number = 5)
# Grid de valores de k
grid_knn <- expand.grid(
k = c(3, 5, 7, 9, 11, 15, 21)
)
# ─── KNN con variables originales ───────────────────────────
modelo_knn <- train(
MeanTemp ~ .,
data = train_df,
method = "knn",
trControl = ctrl_knn,
tuneGrid = grid_knn
)
# Mejor valor de k
print(modelo_knn$bestTune)
# Gráfica k vs RMSE
plot(modelo_knn)
# Predicciones
pred_knn <- predict(modelo_knn, newdata = test_df)
# Evaluación
res_knn <- evaluar_modelo(
"KNN — Original",
y_test,
pred_knn
)
resultados <- rbind(resultados, res_knn)
# ─── KNN con PCA ────────────────────────────────────────────
modelo_knn_pca <- train(
MeanTemp ~ .,
data = train_pca_df,
method = "knn",
trControl = ctrl_knn,
tuneGrid = grid_knn
)
# Mejor valor de k
print(modelo_knn_pca$bestTune)
# Gráfica k vs RMSE
plot(modelo_knn_pca)
# Predicciones
pred_knn_pca <- predict(modelo_knn_pca, newdata = test_pca_df)
# Evaluación
res_knn_pca <- evaluar_modelo(
"KNN — PCA",
y_test,
pred_knn_pca
)
resultados <- rbind(resultados, res_knn_pca)
# Ver resultados actualizados
print(resultados)
# Guardar avance
save.image("proyecto_clima_post_knn_base.RData")
# Comparación actualizada de modelos base con KNN
modelos_base <- resultados %>%
filter(Modelo %in% c(
"LM — Original", "LM — PCA",
"SVR — Original", "SVR — PCA",
"Ridge — Original", "Ridge — PCA",
"KNN — Original", "KNN — PCA"
)) %>%
distinct(Modelo, .keep_all = TRUE)
modelos_base %>%
pivot_longer(cols = c(RMSE, MAE, R2),
names_to = "Metrica",
values_to = "Valor") %>%
ggplot(aes(x = reorder(Modelo, Valor), y = Valor, fill = Metrica)) +
geom_col(position = "dodge", alpha = 0.85) +
facet_wrap(~Metrica, scales = "free_y") +
coord_flip() +
labs(
title = "Comparación de Modelos Base — RMSE, MAE, R²",
x = "Modelo",
y = "Valor"
) +
theme_minimal() +
scale_fill_brewer(palette = "Set2")
library(dplyr)
library(caret)
library(Metrics)
# MODELO MEJORADO: KNN CON FEATURE ENGINEERING
set.seed(42)
# Control de validación cruzada
ctrl_knn_fe <- trainControl(method = "cv", number = 5)
# Grid de valores de k
grid_knn_fe <- expand.grid(
k = c(3, 5, 7, 9, 11, 15, 21)
)
train_knn_fe <- train_fe_numeric
test_knn_fe  <- test_fe_numeric
# KNN con Feature Engineering
modelo_knn_fe <- train(
MeanTemp ~ .,
data = train_knn_fe,
method = "knn",
trControl = ctrl_knn_fe,
tuneGrid = grid_knn_fe
)
# Mejor valor de k
print(modelo_knn_fe$bestTune)
# Gráfica k vs RMSE
plot(modelo_knn_fe)
# Predicciones
pred_knn_fe <- predict(modelo_knn_fe, newdata = test_knn_fe)
# Evaluación
res_knn_fe <- evaluar_modelo(
"KNN — FE",
y_te,
pred_knn_fe
)
resultados <- rbind(resultados, res_knn_fe)
print(res_knn_fe)
# KNN CON FEATURE ENGINEERING + PCA
set.seed(42)
modelo_knn_fe_pca <- train(
MeanTemp ~ .,
data = train_fe_pca,
method = "knn",
trControl = ctrl_knn_fe,
tuneGrid = grid_knn_fe
)
# Mejor valor de k
print(modelo_knn_fe_pca$bestTune)
# Gráfica k vs RMSE
plot(modelo_knn_fe_pca)
# Predicciones
pred_knn_fe_pca <- predict(modelo_knn_fe_pca, newdata = test_fe_pca)
# Evaluación
res_knn_fe_pca <- evaluar_modelo(
"KNN — FE + PCA",
y_te,
pred_knn_fe_pca
)
resultados <- rbind(resultados, res_knn_fe_pca)
print(res_knn_fe_pca)
#COMPARACIÓN FINAL ACTUALIZADA DE TODOS LOS MODELOS
library(dplyr)
library(tidyr)
library(ggplot2)
# Eliminar duplicados y ordenar por RMSE
resultados_final <- resultados %>%
distinct(Modelo, .keep_all = TRUE) %>%
arrange(RMSE)
# Mostrar tabla final actualizada
print(resultados_final)
# Guardar tabla final actualizada
write.csv(
resultados_final,
"resultados_finales_actualizados.csv",
row.names = FALSE
)
# GRÁFICA FINAL — RMSE
grafica_rmse_final <- ggplot(
resultados_final,
aes(x = reorder(Modelo, RMSE), y = RMSE, fill = RMSE)
) +
geom_col(alpha = 0.85) +
coord_flip() +
scale_fill_gradient(low = "#4CAF50", high = "#F44336") +
labs(
title = "Comparación Final — RMSE (menor es mejor)",
x = "Modelo",
y = "RMSE"
) +
theme_minimal()
print(grafica_rmse_final)
# Guardar gráfica
ggsave(
"grafica_final_rmse.png",
plot = grafica_rmse_final,
width = 10,
height = 7,
dpi = 300
)
# GRÁFICA FINAL — R²
grafica_r2_final <- ggplot(
resultados_final,
aes(x = reorder(Modelo, R2), y = R2, fill = R2)
) +
geom_col(alpha = 0.85) +
coord_flip() +
scale_fill_gradient(low = "#F44336", high = "#4CAF50") +
labs(
title = "Comparación Final — R² (mayor es mejor)",
x = "Modelo",
y = "R²"
) +
theme_minimal()
print(grafica_r2_final)
# Guardar gráfica
ggsave(
"grafica_final_r2.png",
plot = grafica_r2_final,
width = 10,
height = 7,
dpi = 300
)
# REAL VS PREDICHO — MEJOR MODELO FINAL
n_final <- min(length(y_te), length(pred_ens_pond))
df_real_pred_final <- data.frame(
Real = y_te[1:n_final],
Predicho = pred_ens_pond[1:n_final]
)
grafica_real_pred_final <- ggplot(
df_real_pred_final,
aes(x = Real, y = Predicho)
) +
geom_point(alpha = 0.2, color = "#2196F3") +
geom_abline(
slope = 1,
intercept = 0,
color = "red",
linetype = "dashed"
) +
labs(
title = "Mejor Modelo Final — Real vs Predicho",
subtitle = "Ensamble ponderado RF + XGBoost + GBM",
x = "Temperatura Real (°C)",
y = "Temperatura Predicha (°C)"
) +
theme_minimal()
print(grafica_real_pred_final)
save.image("proyecto_clima_final_actualizado.RData")
list.files()
file.info("ProyectoFinal.R")$size
savehistory("historial_proyecto.Rhistory")
