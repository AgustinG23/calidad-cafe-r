# =========================================================
# 03 - Pregunta 2
# ¿El origen y el procesamiento determinan a qué perfil sensorial pertenece un café?
# =========================================================
# Se resuelve en dos pasos:
#   Paso 1 (no supervisado): armo los perfiles sensoriales con k-medias,
#           usando los atributos que puntúa el catador.
#   Paso 2 (supervisado, clasificación): predigo el perfil de cada café con
#           las mismas 8 variables de origen y procesamiento de la pregunta 1,
#           usando CART y Random Forest.
#
# Entrada: datos/cafe_limpio.rds   (se genera con 01_limpieza.R)
# Salida:  datos/cafe_perfiles.rds (datos + perfil de cada café)
#          datos/resultados-p2.rds (lo lee el reporte)
# =========================================================

rm(list = ls())

# Paquetes
library(tidyverse)
library(here)
library(factoextra)
library(rpart)
library(rpart.plot)
library(randomForest)
library(caret)

# ---------- Metricas ----------
# Igual que en Titanic, pero con tres clases: accuracy general y,
# para cada perfil, precision y recall.
metricas <- function(real, predicho) {

  cm <- confusionMatrix(
    predicho,
    real
  )

  data.frame(
    Accuracy = cm$overall["Accuracy"],
    Precision_Destacado = cm$byClass["Class: Destacado", "Pos Pred Value"],
    Recall_Destacado = cm$byClass["Class: Destacado", "Sensitivity"],
    Precision_Estandar = cm$byClass["Class: Estándar", "Pos Pred Value"],
    Recall_Estandar = cm$byClass["Class: Estándar", "Sensitivity"],
    Precision_Defectos = cm$byClass["Class: Con defectos en taza", "Pos Pred Value"],
    Recall_Defectos = cm$byClass["Class: Con defectos en taza", "Sensitivity"]
  )
}

# ---------- Cargar dataset ----------
cafe <- readRDS(here("datos/cafe_limpio.rds"))


# =========================================================
# PASO 1: PERFILES SENSORIALES CON K-MEDIAS
# =========================================================

# Atributos sensoriales que forman el perfil.
# No incluyo cupper_points: es la valoración global del catador,
# no una característica de la taza.
vars_sens <- c(
  "aroma", "flavor", "aftertaste", "acidity", "body", "balance",
  "uniformity", "clean_cup", "sweetness"
)

summary(cafe[, vars_sens])

# ---------- Estandarizar ----------
# k-medias trabaja con distancias: si una variable tiene más dispersión que otra,
# pesa más. Estandarizo (media 0, desvío 1) para que todos los atributos pesen igual.
x_sens <- scale(cafe[, vars_sens])

# ---------- Elegir cuántos grupos ----------
# Gráfico del codo: variabilidad total al interior de los grupos según la cantidad de grupos
set.seed(2026)
fviz_nbclust(x_sens, kmeans, method = "wss", nstart = 25)

# Guardo la misma información en una tabla para graficarla en el reporte
codo <- data.frame()

for (k in 1:10) {

  set.seed(2026)
  km <- kmeans(x_sens, centers = k, nstart = 25, iter.max = 50)

  codo <- rbind(
    codo,
    data.frame(
      grupos = k,
      variabilidad_interna = km$tot.withinss
    )
  )
}

# cuánto baja la variabilidad interna al agregar cada grupo (en % del total)
codo <- codo |>
  mutate(
    porcentaje_del_total = 100 * variabilidad_interna / variabilidad_interna[1],
    mejora = lag(porcentaje_del_total) - porcentaje_del_total
  )
codo

# ---------- 3 grupos ----------
# Hallo la solución para 3 grupos, con 25 inicios
set.seed(2026)
k3 <- kmeans(x_sens, centers = 3, nstart = 25, iter.max = 50)

table(k3$cluster)

# proporción de la variabilidad total explicada por los grupos
variabilidad_explicada <- k3$betweenss / k3$totss
variabilidad_explicada

cafe$grupo <- k3$cluster

# ---------- Describir los grupos ----------
# Promedio de cada atributo (en su escala original) por grupo
perfiles <- cafe |>
  group_by(grupo) |>
  summarize(
    cantidad = n(),
    total_cup_points = mean(total_cup_points),
    across(all_of(vars_sens), mean)
  )
perfiles

# Los números de grupo que devuelve kmeans son arbitrarios. Les pongo nombre
# ordenándolos por puntaje total promedio (de menor a mayor).
perfiles <- perfiles |>
  arrange(total_cup_points) |>
  mutate(perfil = c("Con defectos en taza", "Estándar", "Destacado"))
perfiles

# Agrego el nombre del perfil a cada café
cafe <- cafe |>
  left_join(
    select(perfiles, grupo, perfil),
    by = "grupo"
  )

cafe$perfil <- factor(
  cafe$perfil,
  levels = c("Destacado", "Estándar", "Con defectos en taza")
)

table(cafe$perfil)

# Centros de los grupos en escala estandarizada (para el gráfico de perfiles):
# valores positivos = por encima del promedio de todos los cafés
centros <- as.data.frame(k3$centers)
centros$grupo <- 1:3
centros <- centros |>
  left_join(
    select(perfiles, grupo, perfil),
    by = "grupo"
  ) |>
  pivot_longer(
    cols = all_of(vars_sens),
    names_to = "atributo",
    values_to = "valor_estandarizado"
  )
centros

# ¿Qué distingue al grupo con defectos? Cafés con 10 en uniformity, clean_cup y sweetness
sin_descuentos <- cafe |>
  group_by(perfil) |>
  summarize(
    cantidad = n(),
    porcentaje_sin_descuentos = 100 * mean(uniformity == 10 & clean_cup == 10 & sweetness == 10),
    porcentaje_bajo_80 = 100 * mean(total_cup_points < 80),
    puntaje_minimo = min(total_cup_points),
    puntaje_maximo = max(total_cup_points)
  )
sin_descuentos

# ---------- 4 grupos (para el anexo) ----------
# Lo calculo para mostrar qué pasa si se agrega un grupo más
set.seed(2026)
k4 <- kmeans(x_sens, centers = 4, nstart = 25, iter.max = 50)

perfiles_k4 <- cafe |>
  mutate(grupo_k4 = k4$cluster) |>
  group_by(grupo_k4) |>
  summarize(
    cantidad = n(),
    total_cup_points = mean(total_cup_points),
    across(all_of(vars_sens), mean)
  ) |>
  arrange(desc(total_cup_points))
perfiles_k4

cafe <- select(cafe, -grupo)


# =========================================================
# PASO 2: CLASIFICACIÓN DEL PERFIL
# =========================================================
# Variable de respuesta: perfil (Destacado / Estándar / Con defectos en taza).
# Predictoras: las mismas 8 de la pregunta 1 (origen y procesamiento).

datos_p2 <- cafe |>
  select(
    perfil,
    country_of_origin, variety, processing_method,
    altitude_mean_meters, moisture,
    category_one_defects, category_two_defects, quakers
  )

datos_p2 <- as.data.frame(datos_p2)

# ---------- EDA (corto) ----------
# cantidad de cafés por perfil
table(datos_p2$perfil)
round(prop.table(table(datos_p2$perfil)), 3)

# composición de perfiles por país (% de cada perfil dentro del país)
perfil_por_pais <- datos_p2 |>
  group_by(country_of_origin, perfil) |>
  summarize(cantidad = n(), .groups = "drop") |>
  group_by(country_of_origin) |>
  mutate(
    total_pais = sum(cantidad),
    porcentaje = 100 * cantidad / total_pais
  ) |>
  ungroup()
print(perfil_por_pais, n = 60)

# composición de perfiles por método de procesamiento
perfil_por_metodo <- datos_p2 |>
  group_by(processing_method, perfil) |>
  summarize(cantidad = n(), .groups = "drop") |>
  group_by(processing_method) |>
  mutate(
    total_metodo = sum(cantidad),
    porcentaje = 100 * cantidad / total_metodo
  ) |>
  ungroup()
perfil_por_metodo

# ---------- División train/test ----------
# Misma semilla y misma proporción que en la pregunta 1
set.seed(2026)
idx <- sample(
  1:nrow(datos_p2),
  size = 0.8 * nrow(datos_p2)
)
train <- datos_p2[idx, ]
test  <- datos_p2[-idx, ]

table(train$perfil)
table(test$perfil)

# Referencia: si se predijera siempre el perfil más frecuente en train,
# ¿qué proporción de test se acertaría?
perfil_mas_frecuente <- names(
  sort(
    table(train$perfil),
    decreasing = TRUE
  )
)[1]
accuracy_referencia <- mean(test$perfil == perfil_mas_frecuente)
accuracy_referencia

# ---------------------------------------------------------------
# ---------- CART ----------
# ---------------------------------------------------------------
set.seed(2026)
modelo_cart <- rpart(
  perfil ~ .,
  data = train,
  method = "class",
  model = TRUE,       # guarda los datos dentro del modelo (para graficarlo en el reporte)
  control = rpart.control(
    maxdepth = 5,     # Profundidad máxima del árbol
    cp = 0.01         # Mejora mínima para aceptar una división: árbol chico, que se pueda leer
  )
)

rpart.plot(
  modelo_cart,
  type = 2,
  extra = 104,
  fallen.leaves = TRUE
)

pred_cart_train <- predict(
  modelo_cart,
  newdata = train,
  type = "class"
)

pred_cart_test <- predict(
  modelo_cart,
  newdata = test,
  type = "class"
)

# metricas
cm_cart <- confusionMatrix(
  pred_cart_test,
  test$perfil
)
cm_cart

resultados_cart <- rbind(
  data.frame(
    Modelo = "CART",
    Dataset = "Train",
    metricas(
      train$perfil,
      pred_cart_train
    )
  ),

  data.frame(
    Modelo = "CART",
    Dataset = "Test",
    metricas(
      test$perfil,
      pred_cart_test
    )
  )
)

modelo_cart$variable.importance

# ---------------------------------------------------------------
# ---------- RF ----------
# ---------------------------------------------------------------
set.seed(2026)
modelo_rf <- randomForest(
  perfil ~ .,
  data = train,
  ntree = 800,
  mtry = 3,
  nodesize = 5,
  importance = TRUE
)

# error OOB general y por perfil (última fila = con los 800 árboles)
oob <- modelo_rf$err.rate
tail(oob, 1)

pred_rf_train <- predict(
  modelo_rf,
  newdata = train
)

pred_rf_test <- predict(
  modelo_rf,
  newdata = test
)

cm_rf <- confusionMatrix(
  pred_rf_test,
  test$perfil
)
cm_rf

resultados_rf <- rbind(

  data.frame(
    Modelo = "Random Forest",
    Dataset = "Train",
    metricas(train$perfil, pred_rf_train)
  ),

  data.frame(
    Modelo = "Random Forest",
    Dataset = "Test",
    metricas(test$perfil, pred_rf_test)
  )
)

# ---------- Comparación de modelos ----------
resultados_p2 <- rbind(resultados_cart, resultados_rf)
rownames(resultados_p2) <- NULL
resultados_p2[, 3:9] <- round(resultados_p2[, 3:9], 3)
resultados_p2

# Importancia de variables
importance(modelo_rf)
varImpPlot(modelo_rf)

importancia_rf <- as.data.frame(importance(modelo_rf))
importancia_rf$variable <- rownames(importancia_rf)
importancia_rf <- importancia_rf |>
  select(
    variable,
    caida_accuracy = MeanDecreaseAccuracy,
    caida_gini = MeanDecreaseGini
  ) |>
  arrange(desc(caida_accuracy))
importancia_rf

# Matrices de confusión en test como tablas (filas = predicción, columnas = perfil real)
confusion_cart <- as.data.frame(cm_cart$table)
confusion_rf <- as.data.frame(cm_rf$table)


# ---------- Guardar resultados para el reporte ----------
saveRDS(cafe, here("datos/cafe_perfiles.rds"))

saveRDS(
  list(
    # paso 1: perfiles
    vars_sens = vars_sens,
    codo = codo,
    variabilidad_explicada = variabilidad_explicada,
    perfiles = perfiles,
    centros = centros,
    sin_descuentos = sin_descuentos,
    perfiles_k4 = perfiles_k4,
    # paso 2: clasificación
    n_train = nrow(train),
    n_test = nrow(test),
    perfiles_train = table(train$perfil),
    perfiles_test = table(test$perfil),
    perfil_por_pais = perfil_por_pais,
    perfil_por_metodo = perfil_por_metodo,
    perfil_mas_frecuente = perfil_mas_frecuente,
    accuracy_referencia = accuracy_referencia,
    metricas = resultados_p2,
    confusion_cart = confusion_cart,
    confusion_rf = confusion_rf,
    oob_rf = tail(oob, 1),
    importancia_rf = importancia_rf,
    modelo_cart = modelo_cart
  ),
  here("datos/resultados-p2.rds")
)
