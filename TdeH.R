# Clase 2:inferencia
#  autor: SP
# fecha: 2026/08/22
#------------------
library(tidyverse) 
#library(ggplot2)
#library(dplyr)
library(MASS)

#### PREVIO: DISTRIBUCION NORMAL ###
curve(dnorm(x, mean=0, sd=1), 
      from=-4, to=4, lwd=3, col="blue",
      main = "densidad N(0, 1)", xlab = "X", ylab = "f(x)")
## funciones útiles
#dnorm(x, mean, sd)                    # Calcula f(x)
#pnorm(q, mean, sd, lower.tail=TRUE)   # Calcula P(X<q)
#qnorm(p, mean, sd, lower.tail=TRUE)   # Calcula el "cuantil" q tal que P(X<q) = p
#rnorm(n, mean, sd)                    # Genera números aleatorios

#t de Student con parámetro df=3
curve(dt(x, df=3), from=-4, to=4, lwd=2, col="red",
      main = "densidad t_10", xlab = "X", ylab = "f(x)")
curve(dnorm(x, mean=0, sd=1), 
      from=-4, to=4, lwd=2, col="blue",
      main = "densidad N(0, 1)", xlab = "X", ylab = "f(x)",add=T)

###################################
### EJEMPLO 2: datos mtcars #######
###################################

data(mtcars) #de la biblioteca MASS
summary(mtcars)
View(mtcars)
mtcars <- rename(mtcars, rend = mpg) #cambio el nombre de la variable a "rend" por rendimiento
mtcars$am<- ifelse(mtcars$am=="0","automática","manual")
glimpse(mtcars)
View(mtcars)
#queremos probar hipótesis acerca del rendimiento medio.

#Verificamos supuestos:
# pruebas de normalidad: veo si rend sigue distrib Normal H0: ES NORMAL
shapiro.test(mtcars$rend) #para muestras chicas es preferible a KS
#da pvalor= 0,1229 -> es un poco grande, esto dice que puede asumirse normalidad

library("tseries")
jarque.bera.test(mtcars$rend)
#da pvalor=0.33 mejor para decir normalidad
#library("nortest")
#lillie.test(mtcars$rend) #KS con corrección de Lilliefors, no es tan potente como los otros

par(mfrow=c(1, 2))
require(car)  # para qqPlot, más lindos
qqPlot(mtcars$rend, pch=19, id=FALSE,
       main='QQplot para rendimiento',
       xlab='Cuantiles teóricos',
       ylab='Cuantiles muestrales')
hist(mtcars$rend, freq=TRUE,
     main='Histograma',
     xlab='rendimiento',
     ylab='Frecuencia')
par(mfrow=c(1,1))

boxplot(mtcars$rend, col = "blue")
abline(h=20, col="blue")

#Vamos a probar H0: media =20 versus H1: media !=20
#test bilateral de media distinta de 20
t.test(x=mtcars$rend,mu=20,alternative = c("two.sided"),conf.level=0.99) #alternative = c("two.sided", "less", "greater")
# p-value = 0.9328 -> dice que no hay evidencia para Rech H0 (apunta a H0)

#test unilateral H1:media>15
t.test(x=mtcars$rend,mu=15,alternative = c("greater"),conf.level=0.99)
# p-value = 2.027e-05 -> hay evidencia para Rech H0 o sea digo media >15

