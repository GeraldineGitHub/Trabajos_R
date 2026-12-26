# ============================================================
# TP1 - Graduados universitarios y evolución salarial
# ============================================================


# ------------------------------------------------------------
# 1. Carga de la librería
# ------------------------------------------------------------

# Cargamos readxl para poder importar archivos Excel
library(readr)


# ------------------------------------------------------------
# 2. Carga de la base de datos
# ------------------------------------------------------------

# Importamos la base de datos de graduados universitarios
base <- read_csv("base_araucano.csv")


# ------------------------------------------------------------
# 3. Comprensión inicial de la base
# ------------------------------------------------------------

# Exploramos las primeras filas, dimensiones, nombres,
# estructura y resumen de las variables
head(base)
dim(base)
names(base)
str(base)
summary(base)


# ------------------------------------------------------------
# 4. Exploración de variables cualitativas
# ------------------------------------------------------------

# Observamos la cantidad de registros según género
# y según disciplina, incluyendo posibles valores faltantes
table(base$genero_id, useNA = "ifany")
table(base$disciplina_id, useNA = "ifany")
# ------------------------------------------------------------
# 5. Selección de los egresados de Informática
# ------------------------------------------------------------

# Seleccionamos los registros correspondientes a Informática.
# Según el diccionario de datos, corresponde al código 10
# de la variable disciplina_id
base_informatica <- base[base$disciplina_id == 10, ]

# Comprobamos las dimensiones de la nueva base
dim(base_informatica)

# ------------------------------------------------------------
# 6. Comprensión de la base de Informática
# ------------------------------------------------------------

# Verificamos la cantidad de graduados únicos y la cantidad
# de registros correspondientes a cada año
length(unique(base_informatica$id))

table(base_informatica$anio)

# Observamos la distribución de género dentro de Informática
table(base_informatica$genero_id, useNA = "ifany")

# Revisamos los años de egreso de los graduados
table(base_informatica$anioegreso, useNA = "ifany")

# Revisamos los años de nacimiento de los graduados
summary(base_informatica$anionac)

# ------------------------------------------------------------
# 7. Exploración inicial de la variable salario
# ------------------------------------------------------------

# Observamos el tipo de dato de salario
class(base_informatica$salario)

# Contamos cuántos valores están informados y cuántos son NA
sum(!is.na(base_informatica$salario))
sum(is.na(base_informatica$salario))

# Observamos los primeros 20 registros de salario,
# incluyendo posibles valores faltantes
head(base_informatica$salario, 20)

# Observamos los primeros 20 salarios que sí están informados
head(na.omit(base_informatica$salario), 20)

# Contamos la cantidad de valores diferentes de salario
length(unique(base_informatica$salario))

# ------------------------------------------------------------
# 8. Conversión de salario a variable numérica
# ------------------------------------------------------------

# Convertimos salario de texto a número para poder
# realizar posteriormente cálculos estadísticos
#base_informatica$salario_num <- as.numeric(base_informatica$salario)

# Comprobamos que la nueva variable sea numérica
#class(base_informatica$salario_num)

# Obtenemos un resumen estadístico inicial del salario
summary(base_informatica$salario)

# ------------------------------------------------------------
# 9. Exploración de valores extremos
# ------------------------------------------------------------

# Observamos los 10 salarios más bajos
sort(base_informatica$salario, na.last = NA)[1:10]

# Observamos los 10 salarios más altos
tail(sort(base_informatica$salario, na.last = NA), 10)

# ------------------------------------------------------------
# 10. Identificación de valores salariales sospechosos
# ------------------------------------------------------------

# Contamos cuántos registros tienen salarios muy altos
sum(base_informatica$salario > 1000000, na.rm = TRUE)

# Observamos algunos de los salarios superiores a $1.000.000
head(
  sort(
    base_informatica$salario[
      base_informatica$salario > 1000000
    ],
    na.last = NA
  ),
  30
)

# Contamos cuántos valores son extremadamente altos
sum(base_informatica$salario >= 1000000, na.rm = TRUE)

# Observamos cuántos salarios son extremadamente bajos
sum(base_informatica$salario_num < 1000, na.rm = TRUE)
