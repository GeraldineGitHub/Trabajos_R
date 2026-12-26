# clase de regresión lineal simple
# autor: Silvia Pérez
# fechas: septiembre 2026

#para limpieza de memoria:
rm(list=ls())

######Cargamos paquetes a utilizar##########
#library(dplyr) #para manejo de datos. Está incluído en tidyverse, igual que readr y ggplot2
#library(ggplot2)   #para gráficos lindos
library(tidyverse)
library(corrplot)
library(gridExtra)
library(xtable)      # para reportar tablas en LaTex para informes


### RLS con datos de GEISER ########

library(readr)
datos <- read_delim("geyser.csv",delim=";",col_names=T,escape_double = FALSE, 
                    locale = locale(decimal_mark = ",", 
                    grouping_mark = ""),trim_ws = TRUE)

View(datos)
#summary(datos)

#### Podemos revisar los nombres de variables
#https://rdrr.io/github/HarryRosen/hrimodules/man/dbSafeNames.html
dbSafeNames = function(names) {
  names = gsub('[^a-z0-9]+','_',tolower(names))
  names = make.names(names, unique=TRUE, allow_=TRUE)
  names = gsub('.','_',names, fixed=TRUE)
}

colnames(datos) = dbSafeNames(colnames(datos))
View(datos)

#### cuándo tiene sentido pensar en un modelo RLS?
attach(datos) #para indicar que trabajamos con este dataset
cor(duracion,siguiente_g)
#otra opción, si no hicimos attach:
#cor(datos$duracion,datos$siguiente_g)

#### graficamos los datos 
plot(duracion,siguiente_g,xlab='duracion',ylab='siguienteG',main="Gráfico de dispersión")
#más lindo!
ggplot(datos, aes(x=duracion, y=siguiente_g)) + labs(title="Gráfico de dispersión")+
  geom_point( color = "blue") + theme_light()

##### ajustamos el modelo RLS
colnames(datos) #si no recuerdo los nombres de variables..
modelo_rls<-lm(siguiente_g~duracion,data=datos) #no hace falta poner data si hicimos attach

### graficamos la recta ajustada sobre los datos
ggplot(datos, aes(x=duracion, y=siguiente_g))+ 
  geom_point() +
  geom_smooth(method='lm',se=FALSE, col='green') +
  theme_light()

#### cómo extraer información del modelo?
#Dentro de todo objeto de la clase lm hay 
#doce elementos o valores que se pueden utilizar:
names(modelo_rls)
modelo_rls$coefficients

#### Resumen del modelo
summary(modelo_rls)

#xtable(summary(modelo_rls))  #  salida en latex (para usar en informes!)

#### Significatividad del modelo
## analizar F-statistic o pendiente


#### Analisis de supuestos 
#veamos los residuales: y_i - y_i(ajustados)
ei <- siguiente_g- fitted(modelo_rls)
ei2<-residuals(modelo_rls, type='working') #da lo mismo!


# grafico de residuos
plot(ei)
#veo  si los residuos son Normales 
hist(ei)  #histograma con Rbase
summary(ei)

# Test de normalidad de Shapiro-Wilk
ShW.test <- shapiro.test(ei)
print(ShW.test)  # pvalor chico indica NO normal

### Gráficos que vienen implementados para RLS
plot(modelo_rls) #permite obtener 4 gráficos para analizar

#para verlos juntos:
par(mfrow=c(2, 2))
plot(modelo_rls, las=1, col='deepskyblue4')

#### predicción de nuevos casos  
#¿tiene sentido la prediccion en cualquier valor?
x_nuevo<-data.frame(duracion =(c(4.1,3.0,7))) #valores a predecir
summary(datos)

predict(modelo_rls,x_nuevo)

predict(modelo_rls,x_nuevo, interval ="confidence")

###########################
#### EJEMPLO ANSCOMBE #####
## leemos los datos
data("anscombe") #está en el paquete "datasets" base
attach(anscombe)
head(anscombe) #son 4 conjuntos de puntos (x_i,y_i), i=1...4
View(anscombe)
#ajustamos una regresion
mod1<-lm(y1 ~ x1, data = anscombe) # modelo 1
mod1
summary(mod1)
####graficamos todos los conjuntos con la recta

g1<- ggplot(anscombe, aes(x = x1, y = y1))+ 
  geom_point() +
  geom_smooth(method='lm',se=FALSE, col='red')

g2<- ggplot(anscombe, aes(x = x2, y = y2))+ 
  geom_point() +
  geom_smooth(method='lm',se=FALSE, col='red')

g3<- ggplot(anscombe, aes(x = x3, y = y3))+ 
  geom_point() +
  geom_smooth(method='lm',se=FALSE, col='red')

g4<- ggplot(anscombe, aes(x = x4, y = y4))+ 
  geom_point() +
  geom_smooth(method='lm',se=FALSE, col='red')

grid.arrange(g1, g2, g3, g4, top='Cuarteto de Anscombe')


##################################
##### Ejemplo autos ##############
###leemos los datos
autos<- read_xlsx("Autos.xlsx")
View(autos)
str(autos) #estructura. Muestra el tipo de variable



