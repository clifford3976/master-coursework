# Cargar dataset

datosvendedores <- read.csv(
  "C:/Users/Usuario/OneDrive - Universidad Católica Nordestana (UCNE)/Escritorio/datosvendedores.csv",
  fileEncoding = "latin1"
)

View(datosvendedores)
str(datosvendedores)
head(datosvendedores)

names(datosvendedores)
dim(datosvendedores)
summary(datosvendedores)


# Inciso (a)

# Quitar la columna Vendedor

X <- datosvendedores[, -1]

# Verificar
head(X)


# Estandarizar variables

Z <- scale(X)

# Verificar medias ~ 0 y varianzas ~ 1

colMeans(Z)
apply(Z, 2, sd)


# Modelo con m = 2 factores

modelo_2 <- factanal(Z, factors = 2, rotation = "varimax")

modelo_2


# Modelo con m = 3 factores

modelo_3 <- factanal(Z, factors = 3, rotation = "varimax")

modelo_3


# Inciso (b)
# Comunalidades, varianzas específicas y matriz reproducida L L' + Psi


# Matriz de correlaciones observada
R_obs <- cor(Z)

# Modelo con m = 2 factores

L2 <- as.matrix(modelo_2$loadings)
psi2 <- modelo_2$uniquenesses
h2_2 <- rowSums(L2^2)
R_rep_2 <- L2 %*% t(L2) + diag(psi2)

cat("===== MODELO m = 2 =====\n\n")

cat("Matriz de cargas L2:\n")
print(round(L2, 4))

cat("\nComunalidades (m=2):\n")
print(round(h2_2, 4))

cat("\nVarianzas específicas Psi (m=2):\n")
print(round(psi2, 4))

cat("\nVerificación h2 + psi (m=2):\n")
print(round(h2_2 + psi2, 4))

cat("\nMatriz reproducida L L' + Psi (m=2):\n")
print(round(R_rep_2, 4))

cat("\nDiferencia R_obs - R_rep_2:\n")
print(round(R_obs - R_rep_2, 4))


# Modelo con m = 3 factores

L3 <- as.matrix(modelo_3$loadings)
psi3 <- modelo_3$uniquenesses
h2_3 <- rowSums(L3^2)
R_rep_3 <- L3 %*% t(L3) + diag(psi3)

cat("\n\n===== MODELO m = 3 =====\n\n")

cat("Matriz de cargas L3:\n")
print(round(L3, 4))

cat("\nComunalidades (m=3):\n")
print(round(h2_3, 4))

cat("\nVarianzas específicas Psi (m=3):\n")
print(round(psi3, 4))

cat("\nVerificación h2 + psi (m=3):\n")
print(round(h2_3 + psi3, 4))

cat("\nMatriz reproducida L L' + Psi (m=3):\n")
print(round(R_rep_3, 4))

cat("\nDiferencia R_obs - R_rep_3:\n")
print(round(R_obs - R_rep_3, 4))

# Inciso (d)
# Factor scores para m = 3
# Métodos: Bartlett y Regression


# Modelo con scores Bartlett

modelo_3_bartlett <- factanal(
  Z,
  factors = 3,
  rotation = "varimax",
  scores = "Bartlett"
)


# Modelo con scores regression

modelo_3_reg <- factanal(
  Z,
  factors = 3,
  rotation = "varimax",
  scores = "regression"
)


# Extraer puntuaciones

scores_bartlett <- as.data.frame(modelo_3_bartlett$scores)
scores_reg <- as.data.frame(modelo_3_reg$scores)

# Agregar identificador del vendedor
scores_bartlett$Vendedor <- datosvendedores$Vendedor
scores_reg$Vendedor <- datosvendedores$Vendedor

cat("===== SCORES BARTLETT =====\n")
print(head(scores_bartlett, 10))

cat("\n===== SCORES REGRESSION =====\n")
print(head(scores_reg, 10))


# Resumen descriptivo

cat("\n===== RESUMEN BARTLETT =====\n")
print(summary(scores_bartlett))

cat("\n===== RESUMEN REGRESSION =====\n")
print(summary(scores_reg))


# Correlación entre métodos

cat("\n===== CORRELACION ENTRE SCORES =====\n")
print(cor(scores_bartlett[, 1:3], scores_reg[, 1:3]))


# Gráficas básicas

par(mfrow = c(1,2))

plot(scores_bartlett$Factor1, scores_bartlett$Factor2,
     xlab = "Factor 1", ylab = "Factor 2",
     main = "Bartlett: F1 vs F2", pch = 19)
text(scores_bartlett$Factor1, scores_bartlett$Factor2,
     labels = scores_bartlett$Vendedor, pos = 3, cex = 0.7)

plot(scores_reg$Factor1, scores_reg$Factor2,
     xlab = "Factor 1", ylab = "Factor 2",
     main = "Regression: F1 vs F2", pch = 19)
text(scores_reg$Factor1, scores_reg$Factor2,
     labels = scores_reg$Vendedor, pos = 3, cex = 0.7)

# También conviene ver F1 vs F3 y F2 vs F3
par(mfrow = c(1,2))

plot(scores_bartlett$Factor1, scores_bartlett$Factor3,
     xlab = "Factor 1", ylab = "Factor 3",
     main = "Bartlett: F1 vs F3", pch = 19)
text(scores_bartlett$Factor1, scores_bartlett$Factor3,
     labels = scores_bartlett$Vendedor, pos = 3, cex = 0.7)

plot(scores_bartlett$Factor2, scores_bartlett$Factor3,
     xlab = "Factor 2", ylab = "Factor 3",
     main = "Bartlett: F2 vs F3", pch = 19)
text(scores_bartlett$Factor2, scores_bartlett$Factor3,
     labels = scores_bartlett$Vendedor, pos = 3, cex = 0.7)


# 7. Agrupamiento simple con k-means )apoyo para detectar patrones)

set.seed(123)

km_bartlett <- kmeans(scores_bartlett[, 1:3], centers = 3, nstart = 50)
scores_bartlett$Grupo <- km_bartlett$cluster

cat("\n===== ASIGNACION DE GRUPOS (Bartlett) =====\n")
print(scores_bartlett[, c("Vendedor", "Grupo", "Factor1", "Factor2", "Factor3")])

cat("\n===== CENTROS DE LOS GRUPOS =====\n")
print(km_bartlett$centers)

cat("\n===== TAMANO DE LOS GRUPOS =====\n")
print(table(scores_bartlett$Grupo))


# Ver grupos en plano

plot(scores_bartlett$Factor1, scores_bartlett$Factor2,
     xlab = "Factor 1", ylab = "Factor 2",
     main = "Grupos de vendedores (Bartlett)",
     pch = 19)
text(scores_bartlett$Factor1, scores_bartlett$Factor2,
     labels = scores_bartlett$Vendedor, pos = 3, cex = 0.7)