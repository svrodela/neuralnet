library(neuralnet)
#tabla and
a=c(0,0,1,1)
b=c(0,1,0,1)
r=c(0,0,0,1)
datos = data.frame(a,b,r)
datos
red = neuralnet("r ~ a + b", hidden=c(3,3),
                linear.output=FALSE, 
                act.fct="logistic",
                data=datos)
save(red, file = "c:/Modelos Entrenados/modeloT.RData")

plot(red)
predicciones = unlist(red$net.result)

#imprimo las predicciones
predicciones

