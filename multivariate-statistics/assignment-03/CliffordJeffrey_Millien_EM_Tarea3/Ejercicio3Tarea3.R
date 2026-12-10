# Cargar librería
library(robustbase)

# Cargar datos
data(vaso)

# Ver estructura
str(vaso)

# Graficar volumen vs tasa
plot(vaso$Volume, vaso$Rate,
     col = ifelse(vaso$Y == 1, "red", "blue"),
     pch = 19,
     xlab = "Volumen respiratorio",
     ylab = "Frecuencia respiratoria",
     main = "Volumen vs Frecuencia respiratoria",
     xlim = range(vaso$Volume),
     ylim = range(vaso$Rate))

legend("topright",
       legend = c("Vasoconstricción", "No vasoconstricción"),
       col = c("red","blue"),
       pch = 19)

#Analisis discriminante
library(MASS)
modelo_lda <- lda(as.factor(Y) ~ Volume + Rate, data = vaso)
modelo_lda

#Evaluar Clasificacion
pred <- predict(modelo_lda)
table(Real = vaso$Y, Predicho = pred$class)

#Calcula Precision
mean(pred$class == vaso$Y)


#Inciso b,logaritmo
vaso$logVolume <- log(vaso$Volume)
vaso$logRate <- log(vaso$Rate)

#Ajustar el modelo
modelo_lda_log <- lda(as.factor(Y) ~ logVolume + logRate, data = vaso)
modelo_lda_log

#Evaluar clasificacion del modelo log
pred_log <- predict(modelo_lda_log)
table(Real = vaso$Y, Predicho = pred_log$class)

#Calcular precisio log
mean(pred_log$class == vaso$Y)

#Grafica modelo Log
plot(vaso$logVolume, vaso$logRate,
     col = ifelse(vaso$Y == 1, "red", "blue"),
     pch = 19,
     xlab = "log(Volume)",
     ylab = "log(Rate)",
     main = "log(Volume) vs log(Rate)")

legend("topright",
       legend = c("Vasoconstricción", "No vasoconstricción"),
       col = c("red","blue"),
       pch = 19)