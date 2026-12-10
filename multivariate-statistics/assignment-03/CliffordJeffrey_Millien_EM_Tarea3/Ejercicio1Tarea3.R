# Cargar datos
datos <- read.csv("C:/Users/Usuario/OneDrive - Universidad Católica Nordestana (UCNE)/Escritorio/P1-4.csv")

# Renombrar columnas
colnames(datos) <- c("sales", "profit", "assets")

# Ver datos
datos
summary(datos)

# Ajustar modelo de regresión
modelo <- lm(profit ~ sales + assets, data = datos)
summary(modelo)

# Resultados
summary(modelo)

#Intervalos de confianza
# Número de coeficientes
g <- length(coef(modelo))   

# Grados de libertad residuales
df <- modelo$df.residual    

# Coeficientes y errores estándar
b <- coef(modelo)
se <- summary(modelo)$coefficients[,2]

# Intervalos individuales
t_ind <- qt(1 - 0.05/2, df)
IC_ind <- cbind(
  Inferior = b - t_ind*se,
  Superior = b + t_ind*se
)
IC_ind

# Intervalos simultáneos Bonferroni
t_bonf <- qt(1 - 0.05/(2*g), df)
IC_bonf <- cbind(
  Inferior = b - t_bonf*se,
  Superior = b + t_bonf*se
)
IC_bonf

#Intervalos de confianza
confint(modelo, level = 0.95)
confint(modelo, level = 1 - 0.05/3)

#Prueba de razon de verosimilitud
# Modelo reducido bajo H0: beta2 = 0
modelo_red <- lm(profit ~ sales, data = datos)
summary(modelo_red)

# Calcular LRT
RSS0 <- sum(resid(modelo_red)^2)
RSS1 <- sum(resid(modelo)^2)

n <- nrow(datos)

LR <- n * log(RSS0 / RSS1)
LR

1 - pchisq(LR, df = 1)

#Comparar
anova(modelo_red, modelo)

#Graficas
par(mfrow = c(2,2))
plot(modelo)

#Calcular leverage points
hatvalues(modelo)

#verificar
lev <- hatvalues(modelo)
lev

#Superar Umbral
which(lev > 0.6)

#Intervalo de prediccion
nuevo <- data.frame(sales = 100, assets = 500)

predict(modelo, newdata = nuevo, interval = "prediction", level = 0.95)
