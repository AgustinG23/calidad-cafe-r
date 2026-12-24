# ============================================================
# PROYECTO FINAL - Calidad del café (CQI, coffee_ratings.csv)
# 01 - Limpieza de datos
# ============================================================
# Entrada: datos/coffee_ratings.csv  (datos originales, 1339 filas x 43 columnas)
# Salida:  datos/cafe_limpio.rds     (datos limpios, los usan los scripts 02 a 04)
#          datos/resumen-limpieza.rds (cantidades que se citan en el reporte)
# ============================================================


# ---- 0) Paquetes ------------------------------------------------
library(tidyverse)  # dplyr, tidyr, readr, stringr, ggplot2 (visto en clase)
library(here)       # rutas relativas que funcionan igual desde codigo/ y desde reporte/


set.seed(2026)      # fija la semilla para que los resultados aleatorios se repitan


# ---- 1) Carga de datos ------------------------------------------
# Lee el CSV y trata como NA todos los textos que significan "sin dato"
cafe_calif_crudo <- read_csv(
  here("datos", "coffee_ratings.csv"),
  na = c("", "NA", "N/A", "n/a", "NaN", "?", "unknown", "Unknown"))


# ---- 2) Exploración inicial -------------------------------------
dim(cafe_calif_crudo)       # filas | columnas (se espera 1339 x 43)
glimpse(cafe_calif_crudo)   # tipo de dato de cada columna
summary(cafe_calif_crudo)   # estadísticas descriptivas: buscar mínimos en 0 y máximos absurdos

# Cantidad de valores distintos por columna (ordenado de mayor a menor)
cafe_calif_crudo %>%
  summarise(across(everything(), n_distinct)) %>%
  pivot_longer(everything(), names_to = "columna", values_to = "n_unicos") %>%
  arrange(desc(n_unicos)) |> print( n = 43)

# Cantidad de NA por columna (de más a menos faltantes)
sort(colSums(is.na(cafe_calif_crudo)), decreasing = TRUE)

# Cuántos cafés hay de cada especie (Arabica / Robusta)
cafe_calif_crudo %>%
  count(species)

# Cantidad de filas duplicadas exactas
sum(duplicated(cafe_calif_crudo))


# ---- 3) Eliminar columnas que no aportan al análisis -------------
# Nombres, IDs y datos de contacto/certificación: no explican la calidad
cafe_calif <- cafe_calif_crudo %>%
  select(-any_of(c("owner", "farm_name", "lot_number", "mill", "ico_number",
                   "company", "producer", "owner_1",
                   "certification_body", "certification_address" ,"certification_contact")))


# ---- 4) Revisar las columnas de texto ----------------------------
# Guarda los nombres de todas las columnas de tipo texto
cols_texto <- cafe_calif %>% select(where(is.character)) %>% names()

# Recorre cada columna de texto y muestra sus valores más frecuentes
for (col in cols_texto) {
  cat("\n=====", col, "=====\n")
  cafe_calif %>%
    count(.data[[col]], sort = TRUE) %>%
    print(n = 40)   # muestra los 40 más frecuentes
}


# ---- 5) Filtrar especie -----------------------------------------
# Elimino la especie robusta, muy pocos datos.
cafe_calif <- cafe_calif |> filter(species == "Arabica")


# ---- 6) Corregir país de origen ---------------------------------
# chequeo la fila del  NA de country, veo que la que la procesa es Almacafe
cafe_calif |> filter(is.na(country_of_origin)) |> glimpse()

# Miro todas las filas procesadas por Almacafé (socio de Colombia)
cafe_calif |> filter(in_country_partner == "Almacafé") |> view()

#veo que almacafe es colombia , aunque hay filas donde perteneces a EEUU, los cuales habra que corregir tambien.

# Cuántas filas se corrigen, para citarlo en el reporte
pais_faltante <- sum(is.na(cafe_calif$country_of_origin))
pais_almacafe_eeuu <- sum(cafe_calif$in_country_partner == "Almacafé" &
                            cafe_calif$country_of_origin == "United States", na.rm = TRUE)

# El país faltante se completa con Colombia
cafe_calif <- cafe_calif |> mutate(country_of_origin = replace_na(country_of_origin,'Colombia'))

# Las filas de Almacafé cargadas como "United States" se pasan a Colombia
cafe_calif <- cafe_calif |> mutate(country_of_origin = if_else(in_country_partner == "Almacafé" & country_of_origin == "United States", "Colombia", country_of_origin ))

# Control: combinaciones país - región para detectar inconsistencias
cafe_calif |>
  count(country_of_origin, region) |>
  arrange(country_of_origin, region) |>
  print(n = Inf)



# ---- 7) Altitud -------------------------------------------------
# 7.1) Seleccionar solo las columnas de altitud
altitud <- cafe_calif |>
  select(altitude, unit_of_measurement,
         altitude_low_meters, altitude_high_meters, altitude_mean_meters)

# 7.2) Chequeo de los registros en pies:
#      vuelvo a pasar los metros a pies para compararlos con el texto original.
#      Resultado: las columnas _meters ya estaban bien convertidas.
cafe_calif |>
  filter(unit_of_measurement == "ft") |>
  select(unit_of_measurement, altitude,
         altitude_low_meters, altitude_high_meters, altitude_mean_meters) |>
  mutate(
    altitude_low_ft  = round(altitude_low_meters  / 0.3048),
    altitude_high_ft = round(altitude_high_meters / 0.3048),
    altitude_mean_ft = round(altitude_mean_meters / 0.3048)
  ) |>
  view()


# 7.3) Chequeo de los registros en metros: altitudes mayores a 2000 m
#      (ordenadas de mayor a menor) para detectar valores imposibles
cafe_calif |>
  filter(unit_of_measurement == "m" & altitude_low_meters > 2000) |>
  select(country_of_origin,region, unit_of_measurement, altitude,
         altitude_low_meters, altitude_high_meters, altitude_mean_meters) |>
  slice_max(altitude_mean_meters, prop = 1) |>
  view()

# Altitud antes de las correcciones, para contar cuántas filas se corrigen
altitud_antes <- cafe_calif$altitude_mean_meters

# 7.4) Guatemala 190164 m: se perdió el punto decimal -> 1901.64 m
cafe_calif <- cafe_calif |>
  mutate(
    across(c(altitude_low_meters, altitude_high_meters, altitude_mean_meters),
           ~ if_else(country_of_origin == "Guatemala" & .x == 190164,
                     1901.64, .x))
  )

# 7.5) Guatemala 3280 m: fuera de rango (café en Guatemala ~1000-2000 m).
#      3280 ft = 1000 m exactos -> estaba en pies
cafe_calif |>
  filter(country_of_origin == "Guatemala", altitude_mean_meters == 3280) |>
  select(country_of_origin, region, altitude, unit_of_measurement,
         altitude_low_meters, altitude_high_meters, altitude_mean_meters)

# Convierte esas filas de pies a metros
cafe_calif <- cafe_calif |>
  mutate(
    across(c(altitude_low_meters, altitude_high_meters, altitude_mean_meters),
           ~ if_else(country_of_origin == "Guatemala" & .x == 3280,
                     round(.x * 0.3048, 1), .x))
  )

# 7.6) Resto de altitudes imposibles
cafe_calif <- cafe_calif |>
  mutate(
    across(c(altitude_low_meters, altitude_high_meters, altitude_mean_meters),
           ~ case_when(
             # filas 1 y 2: errores de decimal / cero de más
             country_of_origin == "Nicaragua" & .x == 110000 ~ 1100,   # "1100.00 mosl"
             country_of_origin == "Brazil"    & .x == 11000  ~ 1100,   # "11000 metros"
             # filas 3 a 8: estaban en pies -> se pasan a metros
             country_of_origin == "Myanmar"   & .x >= 3800   ~ round(.x * 0.3048, 1),
             country_of_origin == "Indonesia" & .x == 3500   ~ round(.x * 0.3048, 1),
             TRUE ~ .x))   # el resto queda igual
  )

# 7.7) Colombia "1800 meters (5900": high quedó en 5900 y mean en 3850,
#      debería quedar 1800 en las tres columnas.
cafe_calif <- cafe_calif |>
  mutate(across(c(altitude_low_meters, altitude_high_meters, altitude_mean_meters),
                ~ if_else(altitude == "1800 meters (5900", 1800, .x)))

# Cantidad de altitudes corregidas
altitud_corregida <- sum(altitud_antes != cafe_calif$altitude_mean_meters, na.rm = TRUE)

cafe_calif <- cafe_calif |>
  select(-any_of(c("number_of_bags", "bag_weight", "grading_date",
                   "expiration", "in_country_partner", "harvest_year")))

cafe_calif |> count(variety) |> print( n = 40)

cafe_calif <- cafe_calif |>  mutate(variety = replace_na(as.character(variety), "Desconocida"))

cafe_calif |> count(processing_method)

cafe_calif <- cafe_calif |>  mutate(processing_method = replace_na(as.character(processing_method), "Desconocido"))

cafe_calif <- cafe_calif |>  mutate(region = replace_na(as.character(region), "Desconocida"))

# Marca qué cafés tenían la altitud informada, antes de imputar.
# Sirve para graficar en el reporte solo las altitudes reales; no se usa en los modelos.
cafe_calif <- cafe_calif |>
  mutate(altitud_informada = !is.na(altitude_mean_meters))

cafe_calif <- cafe_calif |>
  group_by(country_of_origin) |>
  mutate(altitude_mean_meters = if_else(is.na(altitude_mean_meters),
                                        median(altitude_mean_meters, na.rm = TRUE),
                                        altitude_mean_meters)) |>
  ungroup() |>
  # países sin ningún dato de altitud -> mediana general
  mutate(altitude_mean_meters = replace_na(altitude_mean_meters,
                                           median(altitude_mean_meters, na.rm = TRUE)))

sum(is.na(cafe_calif$altitude_mean_meters))

cafe_calif <- cafe_calif |>
  mutate(moisture = na_if(moisture, 0)) |>              # 0 = no medido -> NA
  group_by(country_of_origin) |>
  mutate(moisture = if_else(is.na(moisture),
                            median(moisture, na.rm = TRUE),
                            moisture)) |>
  ungroup() |>
  mutate(moisture = replace_na(moisture, median(moisture, na.rm = TRUE)))  # países sin datos

cafe_calif <- cafe_calif |>
  mutate(quakers = replace_na(quakers, 0))

cafe_calif <- cafe_calif |>
  select(-altitude, -altitude_low_meters, -altitude_high_meters)

# ---- 8) Ajustes finales ------------------------------------------

cafe_calif |> filter(total_cup_points == 0)

# 8.1) Eliminar el registro vacío (Honduras, todo en 0)
cafe_calif <- cafe_calif |> filter(total_cup_points > 0)

# 8.2) Eliminar columnas que no sirven para modelar
cafe_calif <- cafe_calif |>
  select(-any_of(c("species", "unit_of_measurement", "color", "region")))

# 8.3) Agrupar categorías con pocos cafés en "Other"
cafe_calif <- cafe_calif |>
  mutate(
    variety           = fct_lump_min(variety, min = 10, other_level = "Other"),
    country_of_origin = fct_lump_min(country_of_origin, min = 10, other_level = "Other")
  )

# 8.4) Pasar a factor las columnas de texto que quedan
cafe_calif <- cafe_calif |> mutate(across(where(is.character), as.factor))

glimpse(cafe_calif)
colSums(is.na(cafe_calif))
cafe_calif |> count(variety)
cafe_calif |> count(country_of_origin)


# ---- 9) Guardar ------------------------------------------------
# Cantidades que se citan en el reporte
arabica_con_puntaje <- cafe_calif_crudo$species == "Arabica" &
  cafe_calif_crudo$total_cup_points > 0

resumen_limpieza <- data.frame(
  filas_original = nrow(cafe_calif_crudo),
  columnas_original = ncol(cafe_calif_crudo),
  robusta = sum(cafe_calif_crudo$species == "Robusta"),
  puntaje_cero = sum(cafe_calif_crudo$total_cup_points == 0),
  filas_final = nrow(cafe_calif),
  pais_faltante = pais_faltante,
  pais_almacafe_eeuu = pais_almacafe_eeuu,
  altitud_corregida = altitud_corregida,
  altitud_imputada = sum(!cafe_calif$altitud_informada),
  humedad_imputada = sum(cafe_calif_crudo$moisture[arabica_con_puntaje] == 0),
  variedad_desconocida = sum(cafe_calif$variety == "Desconocida"),
  metodo_desconocido = sum(cafe_calif$processing_method == "Desconocido"),
  paises_original = n_distinct(cafe_calif_crudo$country_of_origin[arabica_con_puntaje], na.rm = TRUE),
  variedades_original = n_distinct(cafe_calif_crudo$variety[arabica_con_puntaje], na.rm = TRUE)
)
resumen_limpieza

saveRDS(cafe_calif, here("datos/cafe_limpio.rds"))
saveRDS(resumen_limpieza, here("datos/resumen-limpieza.rds"))
