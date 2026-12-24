# ============================================================
# PROYECTO FINAL - Calidad del café
# 02 - MODELADO - PREGUNTA 1
# ¿Qué características de origen y procesamiento se asocian
#  a un mayor puntaje total (total_cup_points)?
# Mismo esquema que el script de clase "Boston":
#   train/test 80-20, función metricas(), CART, RF y XGBoost
#   + regresión lineal para interpretar el signo de los efectos
# ============================================================
# Entrada: datos/cafe_limpio.rds   (se genera con 01_limpieza.R)
# Salida:  datos/resultados-p1.rds (lo lee el reporte)
# ============================================================

rm(list = ls())

# Paquetes
library(tidyverse)
library(here)
library(rpart)
library(rpart.plot)
library(randomForest)
library(xgboost)
library(Metrics)
library(gt)

set.seed(2026)

# ---------- Cargar datos limpios ----------
cafe_calif <- readRDS(here("datos/cafe_limpio.rds"))


# ---------- Datos para la pregunta 1 ----------
# Solo variables de ORIGEN y PROCESAMIENTO.
# NO se usan las notas sensoriales (aroma, flavor, ...): su suma ES
# total_cup_points, así que el modelo "haría trampa" (data leakage).
datos_p1 <- cafe_calif |>
  select(total_cup_points,
         country_of_origin, variety, processing_method,      # origen / procesamiento
         altitude_mean_meters, moisture,                      # características del grano
         category_one_defects, category_two_defects, quakers) # defectos

datos_p1 <- as.data.frame(datos_p1)

# Categoría de referencia = la más frecuente de cada variable.
# No cambia las predicciones; hace que cada coeficiente de la regresión lineal
# se lea como la diferencia respecto de un café de México, variedad Caturra y lavado
# (si no, R toma la primera en orden alfabético, por ejemplo "Desconocido").
datos_p1$country_of_origin <- relevel(datos_p1$country_of_origin, ref = "Mexico")
datos_p1$variety <- relevel(datos_p1$variety, ref = "Caturra")
datos_p1$processing_method <- relevel(datos_p1$processing_method, ref = "Washed / Wet")


# ---------- EDA (corto) ----------
dim(datos_p1)
str(datos_p1)
summary(datos_p1)
colSums(is.na(datos_p1))    # tiene que dar todo 0

# variable respuesta
hist(
  datos_p1$total_cup_points,
  main = "Distribución del puntaje total",
  xlab = "total_cup_points",
  breaks = 30
)

boxplot(
  datos_p1$total_cup_points,
  main = "total_cup_points",
  horizontal = TRUE
)


# puntaje según método de procesamiento
boxplot(
  total_cup_points ~ processing_method,
  data = datos_p1,
  main = "Puntaje por método de procesamiento",
  horizontal = TRUE,
  las = 1
)

# correlaciones de las variables numéricas con la respuesta
correlaciones <- cor(datos_p1[, sapply(datos_p1, is.numeric)])
round(correlaciones, 2)
sort(
  correlaciones[, "total_cup_points"],
  decreasing = TRUE
)

orden <- colnames(correlaciones)

cor_long <- correlaciones %>%
  as.data.frame() %>%
  rownames_to_column("var1") %>%
  pivot_longer(-var1, names_to = "var2", values_to = "cor") %>%
  mutate(var1 = factor(var1, levels = orden),
         var2 = factor(var2, levels = rev(orden)))

ggplot(cor_long, aes(var1, var2, fill = cor)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(cor, 2)), size = 3.5) +
  scale_fill_gradient2(low = "#B2182B", mid = "white", high = "#2166AC",
                       midpoint = 0, limits = c(-1, 1), name = "Correlación") +
  labs(title = "Correlaciones entre variables numéricas", x = NULL, y = NULL) +
  coord_fixed() +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        panel.grid = element_blank())

# ---------- División train/test ----------
set.seed(2026)
idx <- sample(
  1:nrow(datos_p1),
  size = 0.8 * nrow(datos_p1)
)

train <- datos_p1[idx, ]
test  <- datos_p1[-idx, ]


# ---------- Función para calcular métricas ----------
metricas <- function(real, predicho) {

  data.frame(
    MSE  = mse(real, predicho),
    MAE  = mae(real, predicho),
    RMSE = rmse(real, predicho),
    R2   = cor(real, predicho)^2
  )
}


# ---------- Modelo base: predecir siempre el promedio ----------
# Referencia: un modelo útil tiene que tener menor error que esto.
pred_base_test <- rep(mean(train$total_cup_points), nrow(test))

referencia <- data.frame(
  MAE  = mae(test$total_cup_points, pred_base_test),
  RMSE = rmse(test$total_cup_points, pred_base_test)
)
referencia


# ---------------------------------------------------------------
# ---------- REGRESIÓN LINEAL ----------
# ---------------------------------------------------------------
modelo_lm <- lm(
  total_cup_points ~ .,
  data = train
)

# Coeficientes: signo positivo = sube el puntaje, negativo = lo baja.
# p-valor < 0.05 = efecto significativo.
summary(modelo_lm)

pred_lm_train <- predict(modelo_lm, newdata = train)
pred_lm_test  <- predict(modelo_lm, newdata = test)

resultados_lm <- rbind(
  data.frame(Modelo = "Regresión lineal", Dataset = "Train",
             metricas(train$total_cup_points, pred_lm_train)),
  data.frame(Modelo = "Regresión lineal", Dataset = "Test",
             metricas(test$total_cup_points, pred_lm_test))
)
resultados_lm

# Tabla de coeficientes con su intervalo de confianza al 95%
coeficientes <- as.data.frame(summary(modelo_lm)$coefficients)
names(coeficientes) <- c("estimacion", "error_estandar", "estadistico_t", "p_valor")
coeficientes$termino <- rownames(coeficientes)

intervalos <- as.data.frame(confint(modelo_lm, level = 0.95))
names(intervalos) <- c("ic_inferior", "ic_superior")
intervalos$termino <- rownames(intervalos)

coeficientes <- coeficientes |>
  left_join(intervalos, by = "termino") |>
  select(termino, estimacion, error_estandar, ic_inferior, ic_superior, p_valor)
coeficientes

# Datos para revisar los supuestos del modelo (gráficos en el anexo del reporte)
diagnostico_lm <- data.frame(
  ajustado = fitted(modelo_lm),
  residuo = residuals(modelo_lm)
)


# ---------------------------------------------------------------
# ---------- CART ----------
# ---------------------------------------------------------------
set.seed(2026)
modelo_cart <- rpart(
  total_cup_points ~ .,     # se usan todas las demás como predictoras
  data = train,
  method = "anova",         # árbol de regresión
  model = TRUE,             # guarda los datos en el modelo, para graficarlo en el reporte
  control = rpart.control(
    maxdepth = 5,           # profundidad máxima del árbol
    minsplit = 20,          # mín. de observaciones para intentar dividir un nodo
    minbucket = 7,          # mín. de observaciones en una hoja
    cp = 0.005              # mejora mínima para aceptar una división
  )
)

pred_cart_train <- predict(modelo_cart, newdata = train)
pred_cart_test  <- predict(modelo_cart, newdata = test)

resultados_cart <- rbind(
  data.frame(Modelo = "CART", Dataset = "Train",
             metricas(train$total_cup_points, pred_cart_train)),
  data.frame(Modelo = "CART", Dataset = "Test",
             metricas(test$total_cup_points, pred_cart_test))
)
resultados_cart

# visualización del árbol
rpart.plot(
  modelo_cart,
  type = 2,
  extra = 101,
  fallen.leaves = TRUE,
  main = "Árbol CART - Puntaje del café"
)

# importancia de variables
barplot(
  sort(modelo_cart$variable.importance),
  horiz = TRUE,
  las = 1,
  main = "Importancia de variables - CART"
)


# ---------------------------------------------------------------
# ---------- RANDOM FOREST ----------
# ---------------------------------------------------------------
set.seed(2026)
modelo_rf <- randomForest(
  total_cup_points ~ .,
  data = train,
  ntree = 800,        # cantidad de árboles
  mtry = 3,           # variables consideradas en cada división (~ 8 predictoras / 3)
  nodesize = 5,       # tamaño mínimo de los nodos terminales
  importance = TRUE   # calcula importancia de variables
)
modelo_rf

pred_rf_train <- predict(modelo_rf, newdata = train)
pred_rf_test  <- predict(modelo_rf, newdata = test)

resultados_rf <- rbind(
  data.frame(Modelo = "Random Forest", Dataset = "Train",
             metricas(train$total_cup_points, pred_rf_train)),
  data.frame(Modelo = "Random Forest", Dataset = "Test",
             metricas(test$total_cup_points, pred_rf_test))
)
resultados_rf

# importancia de variables
importance(modelo_rf)
varImpPlot(modelo_rf, main = "Importancia de variables - Random Forest")

# Importancia como tabla, para el reporte
importancia_rf <- as.data.frame(importance(modelo_rf))
names(importancia_rf) <- c("aumento_error", "pureza_nodos")
importancia_rf$variable <- rownames(importancia_rf)
importancia_rf <- importancia_rf |>
  select(variable, aumento_error, pureza_nodos) |>
  arrange(desc(aumento_error))
importancia_rf


# ---------------------------------------------------------------
# ---------- XGBOOST ----------
# ---------------------------------------------------------------
# xgboost solo acepta números: model.matrix pasa las categóricas a columnas 0/1
x_train <- model.matrix(
  total_cup_points ~ .,
  data = train
)[, -1]

x_test <- model.matrix(
  total_cup_points ~ .,
  data = test
)[, -1]

# variable objetivo
y_train <- train$total_cup_points
y_test  <- test$total_cup_points

# Se usa xgb.DMatrix + xgb.train en lugar de xgboost(data = , label = , ...):
# en la versión nueva del paquete esa forma de llamar a xgboost() da avisos de
# que va a dejar de funcionar. xgb.train funciona igual en versiones viejas y nuevas.
# Los hiperparámetros son los mismos.
dtrain <- xgb.DMatrix(
  data = x_train,
  label = y_train
)

set.seed(2026)
modelo_xgb <- xgb.train(
  params = list(
    objective = "reg:squarederror",  # regresión: minimiza el error cuadrático
    eta = 0.05,                      # learning rate
    max_depth = 4,                   # profundidad máxima de cada árbol
    min_child_weight = 3,            # info mínima en un nodo para dividirlo
    gamma = 0.1,                     # mejora mínima para dividir
    subsample = 0.8,                 # 80 % de las filas en cada árbol
    colsample_bytree = 0.8,          # 80 % de las variables en cada árbol
    lambda = 1,                      # regularización L2
    alpha = 0.1                      # regularización L1
  ),
  data = dtrain,
  nrounds = 300,                     # cantidad de árboles que se agregan
  verbose = 0
)

pred_xgb_train <- predict(modelo_xgb, x_train)
pred_xgb_test  <- predict(modelo_xgb, x_test)

resultados_xgb <- rbind(
  data.frame(Modelo = "XGBoost", Dataset = "Train",
             metricas(y_train, pred_xgb_train)),
  data.frame(Modelo = "XGBoost", Dataset = "Test",
             metricas(y_test, pred_xgb_test))
)
resultados_xgb

# importancia de variables
importancia_xgb <- xgb.importance(model = modelo_xgb)
importancia_xgb
xgb.plot.importance(head(importancia_xgb, 15))


# ---------------------------------------------------------------
# ---------- COMPARACIÓN DE MODELOS ----------
# ---------------------------------------------------------------
resultados_p1 <- rbind(resultados_lm, resultados_cart, resultados_rf, resultados_xgb)
rownames(resultados_p1) <- NULL
resultados_p1[, 3:6] <- round(resultados_p1[, 3:6], 3)
resultados_p1

# tabla para el reporte (solo test)
resultados_p1 |>
  filter(Dataset == "Test") |>
  select(-Dataset) |>
  gt() |>
  tab_header(title = "Pregunta 1: desempeño de los modelos en datos de prueba")

# Predicciones en test, para comparar observado vs. predicho en el reporte
predicciones_test <- data.frame(
  real = test$total_cup_points,
  lm = pred_lm_test,
  cart = pred_cart_test,
  rf = pred_rf_test,
  xgb = pred_xgb_test
)


# ---------- Guardar resultados para el reporte ----------
saveRDS(
  list(
    n_train = nrow(train),
    n_test = nrow(test),
    promedio_train = mean(train$total_cup_points),
    referencia = referencia,
    metricas = resultados_p1,
    coeficientes = coeficientes,
    r2_ajustado_lm = summary(modelo_lm)$adj.r.squared,
    diagnostico_lm = diagnostico_lm,
    modelo_cart = modelo_cart,
    importancia_rf = importancia_rf,
    importancia_xgb = as.data.frame(importancia_xgb),
    predicciones_test = predicciones_test
  ),
  here("datos/resultados-p1.rds")
)
