# ============================================================
# TP N° 2 - EXPLOTACIÓN DE DATOS
# ANÁLISIS EXPLORATORIO - DATASET SPOTIFY
# ============================================================


# ------------------------------------------------------------
# 1. Cargar librería
# ------------------------------------------------------------

# Permite realizar gráficos de matrices de correlación
library(corrplot)


# ------------------------------------------------------------
# 2. Conocer el tamaño del dataset
# ------------------------------------------------------------

# Muestra la cantidad de filas y columnas
dim(spotify_artist_streaming_2020_2025)


# ------------------------------------------------------------
# 3. Conocer la estructura del dataset
# ------------------------------------------------------------

# Muestra las variables, sus tipos de datos y algunos valores
str(spotify_artist_streaming_2020_2025)


# ------------------------------------------------------------
# 4. Obtener un resumen general de los datos
# ------------------------------------------------------------

# Muestra estadísticas básicas de las variables
summary(spotify_artist_streaming_2020_2025)


# ------------------------------------------------------------
# 5. Verificar si existen valores faltantes
# ------------------------------------------------------------

# TRUE  = existen valores NA
# FALSE = no existen valores NA
any(is.na(spotify_artist_streaming_2020_2025))


# ------------------------------------------------------------
# 6. Crear un dataset solamente con variables numéricas
# ------------------------------------------------------------

# Seleccionamos únicamente las columnas numéricas.
# Esto es necesario para poder calcular correlaciones.

spotify_numericas <- spotify_artist_streaming_2020_2025[
  sapply(spotify_artist_streaming_2020_2025, is.numeric)
]


# ------------------------------------------------------------
# 7. Resumen de las variables numéricas
# ------------------------------------------------------------

summary(spotify_numericas)


# ------------------------------------------------------------
# 8. Calcular la matriz de correlaciones
# ------------------------------------------------------------

# Calculamos la correlación entre todas las variables numéricas.

correlaciones <- cor(spotify_numericas)


# Mostrar la matriz de correlaciones

correlaciones

round(correlaciones, 2)


par(mfrow = c(2, 4))

plot(spotify_artist_streaming_2020_2025$log_stream_count,
     spotify_artist_streaming_2020_2025$popularity,
     xlab = "Log Stream Count",
     ylab = "Popularity",
     main = "Popularity vs Log Streams")

plot(spotify_artist_streaming_2020_2025$danceability,
     spotify_artist_streaming_2020_2025$popularity,
     xlab = "Danceability",
     ylab = "Popularity",
     main = "Popularity vs Danceability")

plot(spotify_artist_streaming_2020_2025$energy,
     spotify_artist_streaming_2020_2025$popularity,
     xlab = "Energy",
     ylab = "Popularity",
     main = "Popularity vs Energy")

plot(spotify_artist_streaming_2020_2025$loudness,
     spotify_artist_streaming_2020_2025$popularity,
     xlab = "Loudness",
     ylab = "Popularity",
     main = "Popularity vs Loudness")

plot(spotify_artist_streaming_2020_2025$instrumentalness,
     spotify_artist_streaming_2020_2025$popularity,
     xlab = "Instrumentalness",
     ylab = "Popularity",
     main = "Popularity vs Instrumentalness")

plot(spotify_artist_streaming_2020_2025$tempo,
     spotify_artist_streaming_2020_2025$popularity,
     xlab = "Tempo",
     ylab = "Popularity",
     main = "Popularity vs Tempo")

plot(spotify_artist_streaming_2020_2025$release_year,
     spotify_artist_streaming_2020_2025$popularity,
     xlab = "Release Year",
     ylab = "Popularity",
     main = "Popularity vs Release Year")

plot(spotify_artist_streaming_2020_2025$artist_track_count,
     spotify_artist_streaming_2020_2025$popularity,
     xlab = "Artist Track Count",
     ylab = "Popularity",
     main = "Popularity vs Artist Track Count")

par(mfrow = c(1, 1))


spotify_modelo <- spotify_artist_streaming_2020_2025[
  c("popularity",
    "log_stream_count",
    "danceability",
    "energy",
    "loudness",
    "instrumentalness",
    "tempo",
    "release_year",
    "artist_track_count")
]

str(spotify_modelo)

summary(spotify_modelo)

any(is.na(spotify_modelo))


modelo_completo <- lm(
  popularity ~ log_stream_count +
    danceability +
    energy +
    loudness +
    instrumentalness +
    tempo +
    release_year +
    artist_track_count,
  data = spotify_modelo
)

summary(modelo_completo)               




diccionario ejercicio: 1) def contar_frecuencias(palabras: list[str]) -> dict[str, int]:
    """Recibe una lista de palabras y devuelve un diccionario donde
    las claves son palabras y los valores la cantidad de veces
    que aparece cada una.

    contar_frecuencias(["uno", "dos", "uno"]), {"uno": 2, "dos": 1}
    """



2) def palabra_mas_frecuente(dic: dict[str, int]) -> tuple[int, list[str]]:
    """devuelve la palabra con mayor frecuencia y su frecuencia.
    en caso de que haya empate, se debe retornar la frecuencia maxima y
    todas las palabras que se repiten ese numero de veces"""

3) def fusionar_diccionarios(dic1: dict[str, int], dic2: dict[str, int]) -> dict[str, int]:
    """Devuelve un nuevo diccionario que contiene todas las claves de ambos.
    Si una clave aparece en ambos, el valor debe ser la suma de los dos."""

4) def clave_mas_larga(dic: dict[str, str]) -> str:
    """Recibe un diccionario cuyas claves y valores son strings.
    Devuelve la clave con mayor longitud.
    Si el diccionario está vacío, devuelve cadena vacía."""


Se generó el trámite N° 563957 correctamente.
