# Validación cruzada de: Facturación australiana de comida para llevar (aus_retail)

#Librerias
library(fpp3)

# Filtrar la industria exacta.
datos <- aus_retail
# La serie de facturación australiana de comida para llevar tiene una frecuencia mensual
unique(aus_retail$Industry)
# Se toma "Takeaway food services"
datos_ <- datos |> filter(Industry == "Takeaway food services") |>
  select(State, Industry, Month, Turnover)
# Para cada mes se suman las ocho regiones australianas antes de ajustar los modelos.
serie_ar <- datos_ |> as_tibble() |> group_by(Industry,Month) |>
  summarise(regiones = n_distinct(State), Turnover = sum(Turnover),.groups = "drop") |>
  filter(regiones == 8) |> select(Industry, Month, Turnover) |> arrange(Month) |> 
  as_tsibble(index = Month)

#Gráfica de la serie
autoplot(serie_ar, Turnover) +
  labs(
    x = "Mes",
    y = "$Millones AUD",
    title = "Facturación australiana de comida para llevar"
  )

# Validación cruzada de series temporales 
aus_retail_tr <- serie_ar |>
  stretch_tsibble(.init = 24, .step = 1) |>
  relocate(Industry, Month, .id)
aus_retail_tr

#- Entrenamiento inicial: 24 meses.
#- Avance: un mes por iteración.
#- Horizonte: 12 meses.
# Cada .id marca un corte. Los modelos se vuelven a ajustar en cada corte.
# Se estableció un tamaño inicial de entrenamiento de 24 observaciones mensuales, equivalente 
# a dos ciclos estacionales completos. Esta decisión se fundamenta en la frecuencia mensual 
# de la serie y en la incorporación del método estacional (SNAIVE) dentro de los modelos evaluados. 
# Tomar 24 observaciones nos permite disponer de dos observaciones de cada mes del año desde 
# el primer entrenamiento.

# Ajuste de los modelos
ajuste <- aus_retail_tr |>
  model(
    NAIVE = NAIVE(Turnover),
    DERIVA = RW(Turnover ~ drift()),
    SNAIVE = SNAIVE(Turnover ~ lag("year"))
  )
# Pronósticos
fc <- ajuste |> forecast(h = 12) |> group_by(.id, .model) |>
  mutate(h = row_number()) |> ungroup() |> filter(Month <= max(serie_ar$Month)) |>
  as_fable(response = "Turnover",distribution = Turnover)

# Precisión de la validación cruzada
fc |> accuracy(serie_ar) |> arrange(RMSE)

# Mediante la validación cruzada de series temporales con ventana de entrenamiento expansiva, 
# se determinó que el modelo estacional ingenuo (SNAIVE) presenta el mejor desempeño predictivo 
# global, al obtener un RMSE de 61,2, inferior al obtenido por los modelos con deriva 71,5 e ingenuo 74,8
# en un horizonte de 12 meses

# Mejor modelo por validación cruzada
fc_snaive <- aus_retail_tr |> model(SNAIVE(Turnover ~ lag("year"))) |> forecast(h = 12) |>
  group_by(.id) |> mutate(h = row_number()) |> ungroup() |> filter(Month <= max(serie_ar$Month)) |>
  as_fable(response = "Turnover", distribution = Turnover)
fc_snaive |> accuracy(serie_ar, by = c("h", ".model")) |> ggplot(aes(x = h, y = RMSE)) + geom_point()

# La gráfica del RMSE en función del horizonte de pronóstico para el modelo estacional ingenuo SNAIVE
# presenta una tendencia creciente. Dada la naturaleza del modelo SNAIVE, que utiliza los valores observados 
# en el mismo periodo del año anterior, las diferencias obtenidas se explican por la variación en el conjunto 
# de observaciones evaluadas para cada horizonte durante la validación cruzada.


