# Ejercicio 1

library(ca)

# Tabla de contingencia
tabla <- matrix(c(
  10,0,0,0,
  7,12,0,0,
  0,5,15,0,
  0,0,23,19
), nrow = 4, byrow = TRUE)

rownames(tabla) <- c("M1","M2","M3","M4")
colnames(tabla) <- c("H1","H2","H3","H4")

tabla

# prueba chi-cuadrada
chi <- chisq.test(tabla)
chi

# analisis de correspondencia
corres <- ca(tabla)

summary(corres)

# Coordenadas filas
Cr <- corres$rowcoord
Cr

# Coordenadas columnas
Cc <- corres$colcoord
Cc

# Proyección conjuntas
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

