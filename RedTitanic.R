library(readr)

DatosTitanicEsp <- read_csv("D:/Curso Redes Neuronales/DatosTitanicEsp.csv")

View(DatosTitanicEsp)

#sumar los NA's por cada columna factor 
sum(is.na(DatosTitanicEsp$Vivio))
sum(is.na(DatosTitanicEsp$Sexo))
sum(is.na(DatosTitanicEsp$Edad)) #177 con NA's
sum(is.na(DatosTitanicEsp$ClasePasajero))

DatosTitanicEsp = DatosTitanicEsp[is.na(DatosTitanicEsp$Edad) == FALSE, ] #quito NA's


sum(is.na(DatosTitanicEsp$Edad))
sum(is.na(DatosTitanicEsp$ClasePasajero))


#comprobamos mujeres y niños primero
DatosTitanicEsp$Sexo[DatosTitanicEsp$Sexo == "male"]=0
DatosTitanicEsp$Sexo[DatosTitanicEsp$Sexo == "female"]=1
DatosTitanicEsp$Sexo <- as.numeric(DatosTitanicEsp$Sexo)
DatosTitanicEsp


#install.packages("sass")
library(corrplot)
library(ggplot2)

datos <- DatosTitanicEsp[,c(1:3,5:8)] #seleccionar columnas 1 a 3 y 5 a 8 
datos
corr <- round(cor(datos),2)
corrplot(corr, method="number", type="upper")


#convertí de char a double


#Crear mi red neuronal
library(neuralnet)
red = neuralnet("Vivio ~ Edad + Sexo + ClasePasajero", hidden=c(5,2),
                linear.output=FALSE, 
                act.fct="logistic",
                data=DatosTitanicEsp)
save(red, file = "c:/Modelos Entrenados/modeloTi.RData")

plot(red)

predicciones = unlist(red$net.result)
#imprimo las predicciones
predicciones

# tabla para medir el accuracy > 80
tablita = data.frame(Lo_que_predijo = round(predicciones), 
                     Lo_que_deberia_ser = DatosTitanicEsp$Vivio,
                     Le_atino= round(predicciones) == DatosTitanicEsp$Vivio  )
View(tablita)

accuracy <- sum(Lo_que_predijo == Lo_que_deberia_ser) / length(Lo_que_deberia_ser)

accuracy
  
  
  
  
