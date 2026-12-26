# clase de regresión lineal simple y múltiple
# autor: Silvia Pérez
# fechas: septiembre 2026

######Cargamos paquetes a utilizar##########
#library(dplyr) #para manejo de datos. Está incluído en tidyverse, igual que readr y ggplot2
#library(ggplot2)   #para gráficos lindos
library(tidyverse)
library(corrplot)
library(gridExtra)
library(xtable)      # para reportar tablas en LaTex para informes
library(readxl)

##### Ejemplo autos ##############
###leemos los datos
autos<- read_xlsx("Autos.xlsx")
View(autos)
str(autos) #estructura. Muestra el tipo de variable

#1) vamos a sacar el ID para quedar con todas las variables a analizar
autos<-autos[,-1]
View(autos)
summary(autos)

#2) Veo si hay datos faltantes
any(is.na(autos$horsepower))
which(is.na(autos$horsepower))
autos<-na.omit(autos) #quito los datos con valores faltantes
## autos<-autos[!is.na(autos$horsepower),] #lo mismo de antes, para cuando ya identificamos en qué columna están los NA

#3) renombramos variables

names(autos)<-c("mpg","disp","potencia","peso","aceleracion")

### analizamos un poco los datos: descriptivos
summary(autos)

#4) Vemos correlaciones y graficamos:
correlaciones<-cor(autos) #requiere corrplot. Las variables deben ser numéricas.
correlaciones
corrplot(correlaciones, method="number",tl.col="black",tl.cex=0.8)
corrplot(correlaciones, method="color",tl.col="black",tl.cex=0.8)
#la corr entre mpg y peso es -0.83


## Si quiero ajustar modelo RLS para predecir mpg, cuál parece más conveniente?

#5) MODELOS RLS
modRLS <- lm(mpg~peso,data=autos)
summary(modRLS)

# ver supuestos:
par(mfrow=c(2, 2))
plot(modRLS)
par(mfrow=c(1, 1))

#intervalos de confianza de los coeficientes
confint(modRLS)

## hagamos predicción sobre nuevos valores de peso: 2444,1100,4800

nuevos_pesos<-data.frame(peso=c(2444,1100,4800))
predict(modRLS,nuevos_pesos)
# tienen sentido estas predicciones??


################################
## REGRESION LINEAL MULTIPLE ###
attach(autos)
## PASO 1: ajustamos modelos de regresión múltiple para predecir mpg
mod_full<-lm(mpg~.,data=autos)
#mod_full<-lm(mpg~.-1,data=autos) # si tengo ID en la col1, hay que sacarlo

## PASO 2: analizo significatividad de las variables y del modelo
summary(mod_full)
#xtable(summary(mod_full) ) #  para sacar en latex
# print(xtable(mod_full),digits=4) #para ponerla en latex

## PASO 3: ANALIZO SUPUESTOS
##Analizamos SUPUESTOS estudiando residuos ###
# BASICO: mirar los graficos en el plot
#residuos alrededor de 0: ver en residuos vs predichos
#homogeneidad de varianza: ver en residuos vs predichos
#normalidad de residuos: ver en QQplot / hacer test sobre residuales
par(mfrow=c(2,2))
plot(mod_full)
par(mfrow=c(1,1))

# también pueden analizarse los  residuos con boxplots:
residuos = residuals(mod_full)
summary(mod_full)
boxplot(residuos, col = "blue",horizontal=TRUE,ylim = c(-15,20),main="Box-plot de residuos")

# la NORMALIDAD puede verse también con test:
# Test de normalidad de Shapiro-Wilk (muestras chicas)
## H0: los residuos son normales
norm.test <- shapiro.test(residuos)
print(norm.test)
# Test de normalidad de Kolmogorov-Smirnov (muestras grandes)
library(nortest)
lillie.test(residuos)

#errores independientes (no correlacionados)
#test Durbin Watson
# DW debe ser cercano a 2 y el p-value cercano a 1 para demostrarlo
# un pvalue muy pequenio indica que no hay independencia (están correlacionados)
# La hipotesis nula es que no hay autocorrelacion.
#library(lmtest)
#dwtest(mod_full)  

## PASO 4: influyentes 
# vemos la distancia de Cook
plot(cooks.distance(mod_full))

## PASO 5: multicolinealidad
library(car)
vif(mod_full)
#hay valores por encima de 10!!!


######################################
## Mejoremos buscando otros modelos ##

## proponemos "a ojo" otros modelos
mod_2a<- lm(mpg~peso+potencia,data=autos)
summary(mod_2a)
mod_2b<- lm(mpg~peso+potencia+aceleracion,data=autos)
summary(mod_2b)

plot(autos)
ggpairs(autos) #requiere GGally

### podemos definir nuevas variables para modelo cuadrático:
plot(mpg,peso)
peso2<-peso*peso
mod_3<-lm(mpg~peso+peso2,data=autos)
summary(mod_3)


## METODOS AUTOMATICOS PARA SELECCIONAR VARIABLES:
##  "backward" / "forward" / "both"
modStep_for <- step(mod_full, direction = "forward",trace=F) 
modStep_back <- step(mod_full, direction = "backward",trace=T)
modStep_both <- step(mod_full, direction = "both",trace=F)
summary(modStep_for)
summary(modStep_back)
summary(modStep_both)

#Método de todas las regresiones
#es otra forma de buscar modelos, le paso la formula con todas las variables
#  y el algoritmo muestra la cantidad de modelos con  cantidad de variables que
#  cumplen una bondad minima para ser considerados.
# esto usa library(leaps) rlm y probar todas las combinaciones de modelos 
library(leaps)
todos_RLM <- regsubsets(mpg~.
                        , data = autos
                        , nbest = 2    # cuantos  mejores modelos quiero por cada cantidad de variables
                        , nvmax = 3  # max tamaño del modelo
                        , force.in = NULL, force.out = NULL
                        , method = "exhaustive")

plot(todos_RLM, scale = "adjr2", main = "R^2 ajustado")

resumen <- summary(todos_RLM)
names(resumen)
# lo siguiente indica cuál de la lista del plot de resumen cumple condiciones:
data.frame(Adj.R2=which.max(resumen$adjr2),
              BIC=which.min(resumen$bic))


# COMPARAMOS MODELOS
# podemos hacerlo mirando de a uno 
#o sacar conclusiones de regsubsets
comparacion <- data.frame(
  Modelo = c("Modelo completo","Modelo backward","Modelo cuadratico"),
  R2Aj = c(
    summary(mod_full)$adj.r.squared,
    summary(modStep_back)$adj.r.squared,
    summary(mod_3)$adj.r.squared),
  AIC = AIC(mod_full,modStep_back,mod_3)[,2] #para que no ponga la columna de df
)

comparacion


# una vez elegido el modelo ....OJO!!
## PREDICCION de nuevos datos
nuevo<-data.frame(disp=c(130,152,305),
                  potencia=c(51,49,200),
                  peso=c(2444,3100,4800),
                  peso2=peso^2,
                  aceleracion=c(11,16,14))

predict(mod_3,nuevo) ###TAREA

####################################
############# EXTRAS ##############
#otra forma de ver métricas
library(broom)
model.diag.metrics <- augment(mod_full)
names(model.diag.metrics)
which(model.diag.metrics$.cooksd>0.05) #me dice los casos que tienen mayor COOK 




