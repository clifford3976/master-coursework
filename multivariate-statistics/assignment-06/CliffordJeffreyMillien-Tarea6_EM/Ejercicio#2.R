# Ejercicio 2

library(ca)

# Tabla de contingencia
tabla <- matrix(c(
  42,62,184,207,
  13,28,81,113,
  7,18,54,92
), nrow = 3, byrow = TRUE)

rownames(tabla) <- c(
  "Low_income",
  "Middle_income",
  "High_income"
)

colnames(tabla) <- c(
  "Very_dissatisfied",
  "Somewhat_dissatisfied",
  "Moderately_satisfied",
  "Very_satisfied"
)

tabla

# prueba chi-cuadrada
chi <- chisq.test(tabla)
chi

# analisis de correspondencia
corres <- ca(tabla)
summary(corres)

# extraer coordenadas
Cr <- corres$rowcoord
Cc <- corres$colcoord

Cr
Cc

# grafica conjunta
par(pty = "s")

plot(Cr,
     xlim = range(Cr[,1], Cc[,1]),
     ylim = range(Cr[,2], Cc[,2]),
     xlab = "Coordenada 1",
     ylab = "Coordenada 2",
     main = "Análisis de Correspondencia",
     type = "n")

points(Cr, col = "blue", pch = 19)
points(Cc, col = "red", pch = 17)

text(Cr, labels = rownames(tabla), col = "blue", pos = 3)
text(Cc, labels = colnames(tabla), col = "red", pos = 3)

abline(h = 0, lty = 2)
abline(v = 0, lty = 2)


