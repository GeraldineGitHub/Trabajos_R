# ============================================================
# TRABAJO PRACTICO N.º 2 - EXPLOTACION DE DATOS
# Analisis de Spotify mediante regresion lineal
# ============================================================


# 1. CARGA DE PAQUETES

# Instalar una sola vez si fuera necesario:
# install.packages(c("corrplot", "car", "nortest"))

library(corrplot)
library(car)
library(nortest)


# 2. IMPORTACION DEL ARCHIVO

datos <- read.csv(
  "explotacion de datos/TP2/spotify_artist_streaming_2020_2025.csv",
  stringsAsFactors = FALSE
)

# Exploracion inicial
dim(datos)
str(datos)
summary(datos)

# Comprobar valores faltantes por variable
colSums(is.na(datos))


# 3. PREPARACION DE LOS DATOS

# Crear el logaritmo natural si no existe en la base original
if (!("log_stream_count" %in% names(datos))) {
  datoslogstreamcount<-log(datosstream_count)
}

# Seleccionar las variables que utilizaremos
spotify_modelo <- datos[
  ,
  c(
    "popularity",
    "log_stream_count",
    "danceability",
    "energy",
    "loudness",
    "instrumentalness",
    "tempo",
    "release_year",
    "artist_track_count"
  )
]

# Cambiar los nombres de las variables al español
names(spotify_modelo) <- c(
  "popularidad",
  "log_reproducciones",
  "bailabilidad",
  "energia",
  "volumen_db",
  "instrumentalidad",
  "ritmo_bpm",
  "anio_lanzamiento",
  "cantidad_canciones_artista"
)

# Comprobar dimensiones y valores faltantes
dim(spotify_modelo)
colSums(is.na(spotify_modelo))

# Revisar nombres y tipos de las variables
names(spotify_modelo)
str(spotify_modelo)


# 4. ANALISIS EXPLORATORIO

# Histogramas para observar las distribuciones
par(mfrow = c(1, 3))

hist(
  datos$stream_count,
  main = "Distribucion de reproducciones",
  xlab = "Cantidad de reproducciones",
  col = "plum"
)

hist(
  spotify_modelo$log_reproducciones,
  main = "Logaritmo de reproducciones",
  xlab = "Logaritmo natural",
  col = "lightpink"
)

hist(
  spotify_modelo$popularidad,
  main = "Distribucion de popularidad",
  xlab = "Popularidad",
  col = "lightblue"
)

par(mfrow = c(1, 1))


# 5. CORRELACIONES

# Seleccionar variables para estudiar sus asociaciones lineales
variables_cor <- spotify_modelo[
  ,
  c(
    "popularidad",
    "log_reproducciones",
    "bailabilidad",
    "energia",
    "volumen_db",
    "instrumentalidad",
    "ritmo_bpm",
    "cantidad_canciones_artista"
  )
]

# Calcular y mostrar la matriz de correlaciones
matriz_cor <- cor(variables_cor)

round(matriz_cor, 2)

# Representacion grafica de las correlaciones
corrplot(
  matriz_cor,
  method = "color",
  type = "upper",
  addCoef.col = "black",
  tl.col = "black",
  tl.srt = 45,
  tl.cex = 0.8,
  title = "Matriz de correlaciones",
  mar = c(0, 0, 2, 0)
)


# 6. REGRESION LINEAL SIMPLE

# Analizar la asociacion entre popularidad y reproducciones
modelo_simple <- lm(
  popularidad ~ log_reproducciones,
  data = spotify_modelo
)

summary(modelo_simple)

# Grafico de dispersion y recta estimada
plot(
  popularidad ~ log_reproducciones,
  data = spotify_modelo,
  main = "Popularidad y reproducciones",
  xlab = "Logaritmo de reproducciones",
  ylab = "Popularidad",
  pch = 16,
  col = "gray50"
)

abline(
  modelo_simple,
  col = "red",
  lwd = 2
)


# 7. REGRESION LINEAL MULTIPLE COMPLETA

# MODELO COMPLETO
modelo_completo <- lm(popularidad~.,data = spotify_modelo)
summary(modelo_completo)

# MODELO FILTRADO (log_reproducciones + anio_lanzamiento + instrumentalidad)
modelo_filtrado <- lm(popularidad~log_reproducciones+anio_lanzamiento+instrumentalidad,data = spotify_modelo)
summary(modelo_filtrado)

# MODELO FILTRADO 2 (log_reproducciones + anio_lanzamiento + cantidad_canciones_artista)
modelo_filtrado_2 <- lm(popularidad~log_reproducciones+anio_lanzamiento+cantidad_canciones_artista,data = spotify_modelo)
summary(modelo_filtrado_2)

# MODELO FILTRADO 3 (log_reproducciones + anio_lanzamiento)
modelo_filtrado_3 <- lm(popularidad~log_reproducciones+anio_lanzamiento,data = spotify_modelo)
summary(modelo_filtrado_3)


# 8. MULTICOLINEALIDAD

# Calcular el factor de inflacion de la varianza
vif(modelo_completo)

# 9. SELECCION AUTOMATICA DEL MODELO REDUCIDO

# Aplicar seleccion hacia atras utilizando AIC
modelo_auto <- step(
  modelo_completo,
  direction = "backward"
)

# Mostrar el modelo automatico
summary(modelo_auto)


# 10. COMPARACION DE LOS MODELOS

comparacion <- data.frame(
  Modelo = c(
    "RLS",
    "RLM completa",
    "RLM automatico",
    "RLM filtrado",
    "RLM filtrado 2",
    "RLM filtrado 3"
  ),
  R2 = c(
    summary(modelo_simple)$r.squared,
    summary(modelo_completo)$r.squared,
    summary(modelo_auto)$r.squared,
    summary(modelo_filtrado)$r.squared,
    summary(modelo_filtrado_2)$r.squared,
    summary(modelo_filtrado_3)$r.squared
  ),
  R2Aj = c(
    summary(modelo_simple)$adj.r.squared,
    summary(modelo_completo)$adj.r.squared,
    summary(modelo_auto)$adj.r.squared,
    summary(modelo_filtrado)$adj.r.squared,
    summary(modelo_filtrado_2)$adj.r.squared,
    summary(modelo_filtrado_3)$adj.r.squared
  ),
  AIC = c(
    AIC(modelo_simple),
    AIC(modelo_completo),
    AIC(modelo_auto),
    AIC(modelo_filtrado),
    AIC(modelo_filtrado_2),
    AIC(modelo_filtrado_3)
  )
)

comparacion


# 11. DIAGNOSTICO DEL MODELO FINAL

# Cuatro graficos para revisar los supuestos
par(mfrow = c(2, 2))
plot(modelo_auto)

# Distancia de Cook para estudiar puntos influyentes
plot(
  cooks.distance(modelo_auto),
  main = "Distancia de Cook",
  xlab = "Observacion",
  ylab = "Distancia de Cook"
)

# Resumen de las distancias de Cook
summary(cooks.distance(modelo_auto))

# Prueba de normalidad de Lilliefors
lillie.test(residuals(modelo_auto))


# 12. PREDICCION PARA UN REGISTRO REAL

# Identificar los predictores seleccionados por el modelo final
predictores_finales <- all.vars(
  formula(modelo_auto)
)[-1]

# Tomar los predictores del primer registro
caso <- spotify_modelo[
  1,
  predictores_finales,
  drop = FALSE
]

# Calcular la popularidad estimada
prediccion <- predict(
  modelo_auto,
  newdata = caso
)

# Comparar el valor real con el estimado
comparacion_prediccion <- data.frame(
  Popularidad_real = spotify_modelo$popularidad[1],
  Popularidad_estimada = as.numeric(prediccion),
  Error = spotify_modelo$popularidad[1] -
    as.numeric(prediccion)
)

comparacion_prediccion


# 13. PREDICCION PARA UN NUEVO CASO

# Definir valores ilustrativos para los predictores
nuevo_caso <- data.frame(
  log_reproducciones = c(10,16.3,6.7),
  instrumentalidad = c(0.0,0.9,0.4),
  anio_lanzamiento = c(2023,2024,2025),
  cantidad_canciones_artista = c(1486,400,7000)
)

# Conservar solamente las variables utilizadas por el modelo automatico
nuevo_caso <- nuevo_caso[
  ,
  predictores_finales,
  drop = FALSE
]

# Estimacion puntual
predict(
  modelo_auto,
  newdata = nuevo_caso
)

# Intervalo de prediccion del 95 %
predict(
  modelo_auto,
  newdata = nuevo_caso,
  interval = "prediction",
  level = 0.95
)



# ============================================================
# FIN DEL ANALISIS
# ============================================================
