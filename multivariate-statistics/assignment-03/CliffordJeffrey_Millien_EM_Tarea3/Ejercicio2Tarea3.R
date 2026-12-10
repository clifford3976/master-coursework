# Cargar datos
datos <- read.csv("C:/Users/Usuario/OneDrive - Universidad Católica Nordestana (UCNE)/Escritorio/T1-5.csv")

#Renombrar las variables
datos <- read.csv("C:/Users/Usuario/OneDrive - Universidad Católica Nordestana (UCNE)/Escritorio/T1-5.csv")

colnames(datos) <- c(
  "wind",
  "solar",
  "CO",
  "NO",
  "NO2",
  "O3",
  "HC"
)

head(datos)

#Seleccionar variables que vamos a utilizar
datos2 <- datos[,c("NO2","O3","wind","solar")]

head(datos2)

#Modelo
modelo_NO2 <- lm(NO2 ~ wind + solar, data = datos2)
summary(modelo_NO2)

#Analizar Residuales
par(mfrow=c(2,2))
plot(modelo_NO2)

#Modelo Multivariada
modelo_multi <- lm(cbind(NO2, O3) ~ wind + solar, data = datos2)

summary(modelo_multi)

#Prueba Multivariada(Manova)
anova_multi <- manova(cbind(NO2,O3) ~ wind + solar, data = datos2)

summary(anova_multi)

#Analizar Residuales(Multivariados)
par(mfrow=c(2,2))
plot(lm(NO2 ~ wind + solar, data=datos2))

modelo_O3 <- lm(O3 ~ wind + solar, data = datos2)
par(mfrow=c(2,2))
plot(lm(O3 ~ wind + solar, data=datos2))

#P-values
hatvalues(modelo_O3)

#correlación
cor(datos2[,c("NO2","O3")])

#Prueba multivariada
modelo_manova <- manova(cbind(NO2,O3) ~ wind + solar, data = datos2)
summary(modelo_manova, test="Wilks")