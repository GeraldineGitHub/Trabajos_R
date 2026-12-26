# clase Introductoria a R y RStudio
# objetivos:  manejo básico
# autor: Silvia Pérez
# fechas: 15/8/2026

#fijar directorio 
#setwd("C:/...") #setea el entorno de trabajo. También se hace desde Session->Set working directory
getwd() #para ver en qué entorno estoy

#para limpieza de memoria
rm(list=ls()) #en general rm("objeto") lo borra de memoria

##--TIPOS DE OBJETOS --
#VARIABLE: 
a<-3  #numérico
z<-"Juan" #caracter 

#puedo hacer operaciones
b<-3*a+5
nchar(z)

#variable tipo fecha:
# lo toma como cadena de texto
fecha <- "2024-10-01"
class(fecha)

#factor: es un tipo de dato que considera clases fijas.
genero <- c("hombre", "mujer", "mujer", "mujer", "hombre", "mujer")
class(genero)
summary(genero)
# Vemos que ese vector tiene dos clases, por lo que lo convertimos en factorial
f_genero = factor(genero)
f_genero
summary(f_genero)
#genero<-as.factor(genero)
#La diferencia entre un character y un factor 
#es que el último tiene solo algunos valores permitidos (levels), 
#con un orden interno predefinido (que se respetará a la hora de realizar un gráfico)
# character solo toma como texto

#VECTOR: numerico, alfanumérico, lógico, tipo factor
edad <- c(15, 19, 13, NA, 20)
deporte <- c(TRUE, TRUE, NA, FALSE, TRUE)
comida_fav <- c('hamburguesas', 'pizzas', 'hamburguesas', 'pizzas', 'hamburguesas')

#extraer elementos de un vector:
edad[2]
edad[c(2,3)]
edad[-2]

# DATA FRAME: datos de distinto tipo en una "matriz"
datos <- data.frame(edad, deporte, comida_fav)
View(datos)
#extraer de un dataframe
datos$deporte #saca como vector
datos[2]      #saca como df
datos[['deporte']] #saca como vector
datos['deporte'] #saca como df
#consulto longitud y tipo de un elemento
length(edad)
class(edad)

#otro ejemplo:
INDICE  <- c(500,   500,   500,
             501.8, 401.2, 500.73,
             502.9, 502.4, 490.2)
FECHA  <-  c("Oct-20", "Oct-20", "Oct-20",
             "Nov-20", "Nov-20", "Nov-20",
             "Dic-20", "Dic-20", "Dic-20")
GRUPO  <-  c("Privado_Registrado","Público","Privado_No_Registrado",
             "Privado_Registrado","Público","Privado_No_Registrado",
             "Privado_Registrado","Público","Privado_No_Registrado")
Datos <- data.frame(INDICE, FECHA, GRUPO)
View(Datos)
Datos$FECHA[3]
Datos[Datos$FECHA=="Dic-20",]
#podemos guardar la columna de indices que corresponde a este filtro
# en un objeto que analizaremos luego:
Indices_Dic <- Datos$INDICE[Datos$FECHA=="Dic-20"]
Indices_Dic
mean(Indices_Dic) #calcula el promedio de los valores del vector

# Otro ejemplo de data frame:
mi.df<-data.frame(nombres=c("Fer", "Mara", "Eva"), edad=c(24,12,22))
mi.df

#LISTAS: puede contener objetos como vectores o matrices o df
set.seed(123)
mivec <- runif(5) #genero al azar 5 valores entre 0 y 1
mivec
mimat <- matrix(data=1:12, ncol=6)
mimat
milista <- list(L1=mivec, L2=mimat, L3=datos)
milista 
milista$L2
class(milista$L2)

##--OPERACIONES CON VECTORES --
mivec+edad
mivec*edad
min(edad) #no lo calcula porque hay NA's
min(edad, na.rm=TRUE) #lo segundo indica si pido que remueva NA
is.na(edad) #pregunto si hay NA
edad2<-sort(edad) #ordena
edad2
length(edad2)
class(edad2)

#otras formas de generar vectores:
u<-runif(5,min=10,max=30) 
x <- seq(1,17,by=2)
y<- rep(2,3)
xx<-x[x >= 12] 
xx*y
xx%*%y  #cuál es la diferencia con el anterior?

## --OPERADORES LOGICOS--
mivec< edad #compara en cada posición si se cumple la desigualdad
mivec>=edad  #(ver otros:<= ; != ; ==)

# --ESTRUCTURAS DE CONTROL --
# IF ELSE
# if (si) para que se ejecute únicamente cuando una condición se cumple.
# else (de otro modo) para indicar qué hacer en caso de la condición anterior no se cumpla.

if(4 > 3) {
  "Verdadero"
} else {
  "Falso"
}

# FOR
# permite ejecutar un bucle (loop), realizando una operación para cada elemento de un conjunto de datos.
# La lectura del for seria: "PARA cada elemento EN un objeto, haz la siguiente operación".

dado <- 1:6

for(cara in dado) {
  print(cara ^ 2)
}

# WHILE
# es un tipo de bucle que ocurre mientras una condición es verdadera (TRUE). 

umbral <- 5
valor <- 0

while(valor < umbral) {
  print("Todavía no.")
  valor <- valor + 1
}

## --FUNCIONES --
# algunas básicas:
paste("Pega", "estas", 4, "palabras", sep = " ")
paste0("Pega", "estas", 4, "palabras", sep = " ")

#creo una función que sume los elementos negativos de un vector
sumar_negativos<-function(v)
{
  suma<-0
  for(elem in v)
  {
    if(elem<0)
    {
      suma<-suma+elem
    }
  }
  return(suma)
}
w<-c(4,8,-7,45,-20)
sumar_negativos(w)

#mas fácil:
sum(w[w<0])

# -- INSTALACION DE LIBRERIAS (BIBLIOTECAS) COMPLEMENTARIAS A Rbase
#opcion 1:
install.packages("nombre_de_biblioteca") 
#opcion 2:
#Tools -> Install packages...
#luego para usarlo hay que llamarlo:
#library(nombre_de_biblioteca)

#ejemplo para manejar fechas:
install.packages("lubridate")
library(lubridate)
# Fecha mostrada como un texto pero guardada internamente como un número
fecha <- "2024-10-01"
fecha_date <- as_date(fecha)
class(fecha_date)
fecha + 1
fecha_date +1
fecha_date+365


# --LECTURA DE DATOS EXTERNOS--
#el más básico:
#read.table(file, header, sep, dec) #file.choose() para que abra una ventana
#header: si tiene nombres en 1a fila
#sep=',' si el archivo tiene extensión .csv.
#sep='' si el archivo es txt con espacios por la barra espaciadora.
#sep='\t' si el archivo es txt con espacios por la barra tabuladora.
data<-read.table('abalone.txt', header=F, sep=',', dec='.')
View(data)
#para poner nombre a los datos
#Variables: sexo, longitud,diametro, altura, peso1,peso2,peso3,peso4, cantidad de anillos
names(data)<-c('sexo','longitud','diametro', 'altura', 'peso1','peso2','peso3','peso4', 'n_anillos')
View(data)

#otra forma: leyendo csv
#library(readr)
#read_delim("datos.csv", ";", escape_double = FALSE, locale = locale(decimal_mark = ",", 
#             grouping_mark = ""), trim_ws = TRUE)
#

# -- GUARDAR EN UN ARCHIVO --
# Coma como separador y punto como separador decimal
write.csv(data, "mis_datos.csv")

## AYUDA!!!
?read.delim() # opción 1
help("read.delim") # opcion 2
# opcion 3: ir a pantalla de Help 


