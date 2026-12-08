#librerias
library(fpp3)
library(here)
library(readr)

here::i_am("Presentación.R")
here()

#Apertura de la base de datos 
precipitaciones <- read_csv(here('data', 'data.csv'), col_types = cols(Fecha = col_date())) |>  
  mutate(Fecha = yearmonth(Fecha)) |>  as_tsibble(key = Estacion, index = Fecha)
head(precipitaciones)

unique(precipitaciones$NombreEstacion)# Nos da un total de 943 estaciones meteorológicas, 
#de las cuales se tomará la estación QUEROCHACA(UTA) ubicada en Tungurahua.

#Se toma la estación QUEROCHACA(UTA) y una filtración de los años mayores a 1990, para poder hacer 
#un análisis de la precipitación en la zona de estudio.
Prec_Estacion<- precipitaciones  |>  fill_gaps() |>  filter(NombreEstacion == 'QUEROCHACA(UTA)',Año>1990) 
head(Prec_Estacion)

#Los datos presentan información hasta el año 2018

#Gráfica temporal de la precipitación en la estación QUEROCHACA(UTA)
Prec_Estacion |>  autoplot(Precipitación) +
  labs(x = "Fecha", y = "Precipitación", title = 'Precipitaciones en la Estación Querochaca')

#-----------------------------------------------------------------------------------------------------
#Análisis exploratorio de la precipitación en la estación QUEROCHACA(UTA)

Patron_Estacion <- precipitaciones |>  filter(NombreEstacion == 'QUEROCHACA(UTA)') |> 
  fill_gaps()  |>  gg_season(Precipitación, period = "year") +
  labs(x = "Mes", y = "Precipitación", title = 'Patron de Precipitaciones-Estación Querochaca')
Patron_Estacion

#Variación de las precipitaciones por mes y promedio mensual 
Var_Estacion <- precipitaciones  |>  filter(NombreEstacion == 'QUEROCHACA(UTA)') |> 
  fill_gaps() |> gg_subseries(Precipitación) +
  labs(x = "Año", y = "Precipitación", title = 'Variación de Precipitaciones-Estación Querochaca')
Var_Estacion

#Autocorrelación de la precipitación en la estación QUEROCHACA(UTA)
Prec_Estacion |> ACF(Precipitación) |>autoplot() +
  labs(x = "retardo", y = "ACF", title = "Precipitación en la Estación Querochaca")

#-----------------------------------------------------------------------------------------------------
#Definición de modelos 

#Modelo 1.: Modelo de Tendencia
Prec_Estacion |> model(TSLM(Precipitación ~ trend())) |> gg_tsresiduals() +
              labs(x = "Precipitación", y = "Residuos de innovación",title = "Modelo TSLM con tendencia")
res_t <- Prec_Estacion |> model(TSLM(Precipitación ~ trend()))|>augment()
mean(res_t$.resid, na.rm = TRUE)
#Modelo 2.: Modelo de Drift
Prec_Estacion |> model(NAIVE(Precipitación))|> gg_tsresiduals()+
  labs(x = "Precipitación", y = "Residuos de innovación",title = "Modelo NAIVE")
res_naive <- Prec_Estacion |> model(NAIVE(Precipitación))|>augment()
mean(res_naive$.resid, na.rm = TRUE)

#Modelo 3.: Modelo de SNAIVE
Prec_Estacion |> model(SNAIVE(Precipitación ~ lag("3 year"))) |> gg_tsresiduals() +
              labs(x = "Precipitación", y = "Residuos de innovación", title = "Modelo SNAIVE")
res_snaive <- Prec_Estacion |> model(SNAIVE(Precipitación ~ lag("3 year")))|>augment()
mean(res_snaive$.resid, na.rm = TRUE)

#Modelo 4.: Modelo  TSLM con tendencia y estacionalidad
Prec_Estacion |> model(TSLM(Precipitación ~ trend() + season())) |> gg_tsresiduals() +
  labs(x = "Precipitación", y = "Residuos de innovación", title = "Modelo TSLM con tendencia y estacionalidad")

res_tslm <- Prec_Estacion |> model(TSLM(Precipitación ~ trend() + season()))|>augment()
mean(res_tslm$.resid)

#-----------------------------------------------------------------------------------------------------
#Predicción de Precipitaciones en la estación QUEROCHACA(UTA) para los próximos 6 meses

#Datos de entrenamiento y prueba
# Ordenar la serie y calcular cuántos meses corresponden al 80 %
Prec_Estacion <- Prec_Estacion |> arrange(Fecha)
n_train <- floor(0.80 * nrow(Prec_Estacion))

# Fechas del corte en formato "AAAA-MM"
fin_train   <- format(as.Date(Prec_Estacion$Fecha[n_train]), "%Y-%m")
inicio_test <- format(as.Date(Prec_Estacion$Fecha[n_train + 1L]), "%Y-%m")

# Entrenamiento: desde el inicio hasta el mes de corte
train <- Prec_Estacion |> filter_index(. ~ fin_train)

# Prueba: desde el mes siguiente al corte hasta el final
test <- Prec_Estacion |> filter_index(inicio_test ~ .)

# Verificar cuántos meses quedaron en cada grupo
c(Entrenamiento = nrow(train), Prueba = nrow(test))

#Entrenamiento de modelos
prec_fit <- train |> model(
    `Naïve` = NAIVE(Precipitación),
    `SNaïve` = SNAIVE(Precipitación~ lag("3 year")),
     TSLM = TSLM(Precipitación ~ trend() + season())
  )
#Predicción de los meses restantes
prec_fc <- prec_fit |> forecast(h = nrow(test))

prec_fc |> autoplot(train, level = NULL) +
  autolayer(test, Precipitación) +
  labs(x = "Mes", y = "Precipitación",
    title = "Pronósticos de precipitación en la estación Querochaca") +
    guides(colour = guide_legend(title = "Modelo"))


#Pronostico de precipitación para los próximos 6 meses 
m_tslm <- Prec_Estacion |> model(TSLM(Precipitación ~ trend() + season()))
m_tslm |>forecast(h = "6 months") |>autoplot(Prec_Estacion) 
#Prueba de Box-Pierce lag=2*m, con m período de estacionalidad
res_tslm |> features(.innov, box_pierce, lag = 24)
#Prueba de Ljung-Box
res_tslm |> features(.innov, ljung_box, lag = 24)

m_snaive <- Prec_Estacion |> model(SNAIVE(Precipitación~ lag("3 year")))
m_snaive |>forecast(h = "6 months") |>autoplot(Prec_Estacion)
#Prueba de Box-Pierce
res_snaive |> features(.innov, box_pierce, lag = 24)
#Prueba de Ljung-Box
res_snaive |> features(.innov, ljung_box, lag = 24)

m_naive <- Prec_Estacion |> model(NAIVE(Precipitación))
m_naive |>forecast(h = "6 months") |>autoplot(Prec_Estacion)
#Prueba de Box-Pierce
res_naive |> features(.innov, box_pierce, lag = 24)
#Prueba de Ljung-Box
res_naive |> features(.innov, ljung_box, lag = 24)




