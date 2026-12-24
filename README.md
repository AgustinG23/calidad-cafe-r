# ¿Qué hace que un café sea bien puntuado?

Proyecto final de la Certificación en Ciencia de Datos (2026).

El reporte analiza las evaluaciones de café del Coffee Quality Institute (CQI) para responder dos preguntas:

| | Pregunta | Tipo de problema | Métodos |
|---|---|---|---|
| P1 | ¿Qué características de origen y procesamiento se asocian a un mayor puntaje? | Regresión | Regresión lineal, CART, Random Forest, XGBoost |
| P2 | ¿El origen y el procesamiento determinan a qué perfil sensorial pertenece un café? | Clasificación (los perfiles se construyen antes con k-medias) | K-medias, CART, Random Forest |

## Estructura de la carpeta

```
proyecto
 |-- README.md
 |-- proyecto.Rproj            proyecto de RStudio (abrir este archivo para trabajar)
 |-- datos
 |    |-- coffee_ratings.csv   datos originales (1339 cafés x 43 variables)
 |    |-- cafe_limpio.rds      datos limpios              (lo genera 01_limpieza.R)
 |    |-- resumen-limpieza.rds resumen de la limpieza     (lo genera 01_limpieza.R)
 |    |-- resultados-p1.rds    resultados de la pregunta 1 (lo genera 02_pregunta1.R)
 |    |-- cafe_perfiles.rds    datos limpios + perfil     (lo genera 03_pregunta2.R)
 |    |-- resultados-p2.rds    resultados de la pregunta 2 (lo genera 03_pregunta2.R)
 |-- codigo
 |    |-- 01_limpieza.R        limpieza y transformación de los datos
 |    |-- 02_pregunta1.R       regresión: lineal, CART, Random Forest y XGBoost
 |    |-- 03_pregunta2.R       perfiles con k-medias y clasificación: CART y Random Forest
 |-- reporte
      |-- reporte.qmd          reporte en Quarto
      |-- reporte.html         reporte renderizado
```

## Cómo reproducir el reporte

1. Abrir `proyecto.Rproj` en RStudio. Todas las rutas son relativas a la carpeta del proyecto (se usa el paquete `here`), por lo que no hay que cambiar ninguna ruta.
2. Instalar los paquetes necesarios, si no están instalados:

   ```r
   install.packages(c(
     "tidyverse", "here", "gt",
     "rpart", "rpart.plot", "randomForest", "xgboost",
     "Metrics", "caret", "factoextra"
   ))
   ```

3. Renderizar `reporte/reporte.qmd` (botón *Render* de RStudio o `quarto render reporte/reporte.qmd`). El reporte lee los archivos `.rds` de la carpeta `datos`, que ya están incluidos, y genera `reporte/reporte.html`.

Para regenerar los resultados desde los datos originales, ejecutar antes los scripts de la carpeta `codigo` **en orden**, porque cada uno usa lo que guardó el anterior:

```r
source("codigo/01_limpieza.R")
source("codigo/02_pregunta1.R")
source("codigo/03_pregunta2.R")
```

Este esquema (los modelos se entrenan en scripts y el reporte solo importa los resultados) es el que se vio en clase para no reentrenar los modelos cada vez que se renderiza el documento.

Los scripts y el reporte están guardados con codificación UTF-8 (la que define `proyecto.Rproj`) y requieren R 4.2 o superior.

Paquetes que usa cada parte:

- Reporte (`reporte.qmd`): `tidyverse`, `gt`, `here`, `rpart.plot`.
- Scripts (`codigo/`): `tidyverse`, `here`, `gt`, `rpart`, `rpart.plot`, `randomForest`, `xgboost`, `Metrics`, `caret`, `factoextra`.

## Datos

Evaluaciones de café del Coffee Quality Institute, recolectadas de sus páginas de reseñas en enero de 2018 por James LeDoux y distribuidas por el proyecto TidyTuesday (semana del 7 de julio de 2020):

- <https://rfordatascience.github.io/tidytuesday/data/2020/2020-07-07/readme.html>
- <https://github.com/jldbc/coffee-quality-database>

## Versiones utilizadas

El reporte incluido se generó con R 4.5.3 y Quarto 1.11, con estos paquetes: tidyverse 2.0.0 (dplyr 1.2.1, ggplot2 4.0.4), gt 1.4.0, here 1.0.2, rpart 4.1.27, rpart.plot 3.1.5, randomForest 4.7-1.2, xgboost 3.4.2, caret 7.0-1, Metrics 0.1.4 y factoextra 2.2.0.

Todos los pasos con componente aleatorio usan la semilla 2026. Con otras versiones de los paquetes (en especial de `xgboost`) los valores pueden cambiar en algún decimal. Los números del texto del reporte se toman directamente de los resultados, así que se actualizan solos; las descripciones de los árboles y los órdenes de importancia, en cambio, están escritos a mano y habría que revisarlos si se cambia algo de la limpieza o de los modelos.
