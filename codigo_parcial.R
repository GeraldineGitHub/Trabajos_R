## EJERCITACION: ALGORITMOS DE CLASIFICACION
# EJEMPLO VINOS: winetaste

library(ggplot2)
library(readxl)
library(readr) #mia
library(class) # para knn
library(GGally) #para matriz de graficos
library(caret) #para matriz de confusion y función train
library(gridExtra)
library(dplyr)
library(rpart)  # para arboles 
library(rpart.plot)  # graficos lindos
library(randomForest)


##Cargar datos
library(readr)
datos <- read_delim("winetaste.csv", 
                        delim = ";", escape_double = FALSE, locale = locale(decimal_mark = ","), 
                        trim_ws = TRUE)
View(datos)
str(datos)

##cargar datos yo csv
library(readr)

datos <- read_delim(
  file.choose(),
  delim = ";",
  escape_double = FALSE,
  locale = locale(decimal_mark = ","),
  trim_ws = TRUE
)

View(datos)
str(datos)

#cargar un archivo Excel (.xlsx)
library(readxl)

datos <- read_excel(file.choose())

View(datos)
str(datos)

#saco ID
datos<-datos[,-1]
#convertimos a factor la variable de clase
datos$taste<-as.factor(datos$taste)
str(datos)

## 1) Análisis Exploratorio básico para identificar outliers

summary(datos) 
ggpairs(datos)

## 2) Separar en train/test 80/20
set.seed(111)
indices <- createDataPartition(y = datos$taste, p = 0.8, list = FALSE)
entreno <- datos[indices, ] 
testeo <- datos[-indices, ]

#compruebo la separacion
nrow(entreno)
nrow(testeo)

## 3) CLASIFICACION ##

## 3.a) KNN
## KNN eligiendo el k por Cross Validation #####
set.seed(123)
knnEntrenado <- train(taste ~ ., 
                      data = entreno, 
                      method = "knn",  
                      tuneLength = 20, # opcion para decir #valores de k que le pido que pruebe
                      #tuneGrid = valores, # opcion para decir la grilla a recorrer
                      trControl = trainControl(method="cv", number = 5) ,
                      preProcess = c("center","scale")
)
knnEntrenado
#para evaluar:
knnPrediccion <- predict(knnEntrenado, newdata = testeo ) #da la clase predicha
head(knnPrediccion)
#Veamos las métricas de siempre:
confu_KNN<-confusionMatrix(knnPrediccion, testeo$taste,positive = "good") # decir el positivo

#ver metricas
confu_KNN

## 3.b) Árboles

### PRE y POSTPODA del arbol ###
# puede hacerse antes, fijando parámetros  o después, viendo cp
# maxdepth =  profundidad máxima del árbol  
# minsplit = numero mínimo de obs en un nodo intermedio 

### apliquemos prepoda 
control.poda <- rpart.control(maxdepth = 5, minsplit = 10)
arbol1<- rpart(
  formula = taste ~ ., data =entreno,
  method = "class",  control = control.poda)
rpart.plot(arbol1)
plotcp(arbol1, upper = "splits")

#proponemos arboles controlando cp
arbol2 <- rpart(
  formula = taste ~ ., data = entreno,
  method = "class",  cp = 0.062 )

plotcp(arbol2, upper = "splits") 
print(arbol2)
rpart.plot(arbol2,yesno = T,cex = 0.3)

##vemos clasificacion de arboles:
predi1 <- predict(arbol1, newdata = testeo, type = "class") 
confu_arbol1<-confusionMatrix(predi1,testeo$taste,positive = "good")

predi2 <- predict(arbol2, newdata = testeo, type = "class") 
confu_arbol2<-confusionMatrix(predi2, testeo$taste,positive = "good") # decir el positivo

## 3.c) Random Forest
modelo.rf1 <- randomForest(taste ~ ., data=entreno) #el default es 500 arboles y mtry=sqrt(predictores)
modelo.rf1
plot(modelo.rf1, main = "Error OOB - modelo.rf1")
legend(
  x = "topright",                        # Posición de la leyenda
  legend = colnames(modelo.rf1$err.rate), # Nombres: OOB general y cada clase
  col = 1:ncol(modelo.rf1$err.rate),      # Paleta de colores automática de R
  lty = 1:ncol(modelo.rf1$err.rate),      # Tipos de línea asignados por plot()
  cex = 0.5                              # Tamaño del texto de la leyenda
)
# podemos ver que se estabiliza en 50 aprox
modelo.rf2 <- randomForest(taste ~ ., data=entreno,ntree=50, mtry=4) 
modelo.rf2
qplot(y=modelo.rf2$err.rate[,1], main="randomForest, OOB, 50 arboles, 4 variables", 
      ylab="Error OOB", xlab="Cantidad de arboles")

# veamos la predicción en test:
# Veamos la matriz de confusion en el conjunto de test:
prediccion.rf1 <- predict(modelo.rf1, newdata=testeo, type="class")
confu_rf1<-confusionMatrix(prediccion.rf1, testeo$taste,positive = "good")

prediccion.rf2 <- predict(modelo.rf2, newdata=testeo, type="class")
confu_rf2<-confusionMatrix(prediccion.rf2, testeo$taste,positive = "good")


## 4) COMPARACION DE CLASIFICADORES EN TEST:

metricas_KNN <- data.frame(Model = "KNN",
                                 Accuracy = confu_KNN$overall["Accuracy"],
                                 Sensitivity = confu_KNN$byClass["Sensitivity"],
                                 Specificity = confu_KNN$byClass["Specificity"],
                                 Precision = confu_KNN$byClass["Pos Pred Value"])
metricas_arbol1 <- data.frame(Model = "Arbol 1",
                                 Accuracy = confu_arbol1$overall["Accuracy"],
                                 Sensitivity = confu_arbol1$byClass["Sensitivity"],
                                 Specificity = confu_arbol1$byClass["Specificity"],
                                 Precision = confu_arbol1$byClass["Pos Pred Value"])
metricas_arbol2 <- data.frame(Model = "Arbol 2",
                                 Accuracy = confu_arbol2$overall["Accuracy"],
                                 Sensitivity = confu_arbol2$byClass["Sensitivity"],
                                 Specificity = confu_arbol2$byClass["Specificity"],
                                 Precision = confu_arbol2$byClass["Pos Pred Value"])
metricas_RF2 <- data.frame(Model = "RF2",
                              Accuracy = confu_rf2$overall["Accuracy"],
                              Sensitivity = confu_rf2$byClass["Sensitivity"],
                              Specificity = confu_rf2$byClass["Specificity"],
                              Precision = confu_rf2$byClass["Pos Pred Value"])

comparacion_metricas <- rbind(metricas_KNN, metricas_arbol1,metricas_arbol2,metricas_RF2)
rownames(comparacion_metricas) <- NULL
print(comparacion_metricas)
 
 #n= 1001 Significa que el árbol se construyó con 1001 observaciones del conjunto de entrenamiento.
 #338: cantidad de errores si clasificáramos todas las observaciones como good
 #clase mayoritaria y, por lo tanto, la predicción del nodo
 #Confusion matrix: 208 casos bad fueron clasificados correctamente.
#En cada división de los árboles se consideran 3 variables candidatas

#¿Qué es un árbol de decisión?
#Es un algoritmo de clasificación que permite asignar una categoría a un caso mediante una serie de 
preguntas o condiciones.

#Accuracy={VP+VN}/{VP+VN+FP+FN}
#Precision={VP}/{VP+FP}
#Specificity={VN}/{VN+FP}
#Porcentaje de variabilidad explicada:
#Criterio de Kaiser
