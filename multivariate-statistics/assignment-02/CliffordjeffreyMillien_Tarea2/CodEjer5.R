############################################################
# Ejercicio 5 - Estadística Multivariada
# Datos: datos_osos.xlsx
# 7 osas medidas a los 2, 3, 4 y 5 años
############################################################

library(readxl)
datos <- read_excel("C:/Users/Usuario/OneDrive - Universidad Católica Nordestana (UCNE)/Escritorio/Estadistica Multivariada/datos_osos.xlsx")

# Verificar dimensiones y nombres
dim(datos)      # debe dar 7 4
names(datos)
head(datos)

# Convertir a matriz
X <- as.matrix(datos)

n <- nrow(X)    # tamaño de muestra
p <- ncol(X)    # número de variables

# Media y covarianza
xbar <- colMeans(X)
S <- cov(X)

xbar
S

# ---------------------------------------------------------
# 2) Inciso (a): Intervalos simultáneos T^2 para las medias
# ---------------------------------------------------------

alpha <- 0.05

# Constante crítica de Hotelling
c <- (p*(n-1)/(n-p)) * qf(1-alpha, p, n-p)
c

# Intervalos simultáneos para cada media
half <- sqrt(c) * sqrt(diag(S)/n)

IC_T2_means <- cbind(
  Inferior = xbar - half,
  Superior = xbar + half
)

rownames(IC_T2_means) <- colnames(X)
IC_T2_means

# ---------------------------------------------------------
# 3) Inciso (b): Intervalos T^2 para aumentos sucesivos
# ---------------------------------------------------------

# Matriz de contrastes
C <- rbind(
  c(-1,  1,  0,  0),  # mu3 - mu2
  c( 0, -1,  1,  0),  # mu4 - mu3
  c( 0,  0, -1,  1)   # mu5 - mu4
)

# Estimaciones
est <- as.vector(C %*% xbar)

# Varianzas
var <- diag(C %*% S %*% t(C)) / n

# Intervalos
half_inc <- sqrt(c * var)

IC_T2_inc <- cbind(
  Inferior = est - half_inc,
  Superior = est + half_inc
)

rownames(IC_T2_inc) <- c("mu3-mu2", "mu4-mu3", "mu5-mu4")
IC_T2_inc

# ---------------------------------------------------------
# 4) Inciso (c): Elipse T^2 para (mu3-mu2, mu5-mu4)
# ---------------------------------------------------------

A <- rbind(
  c(-1, 1, 0, 0),   # mu3 - mu2
  c( 0, 0,-1, 1)    # mu5 - mu4
)

theta_hat <- as.vector(A %*% xbar)
Sigma_theta <- A %*% S %*% t(A)

# Descomposición espectral
E <- eigen(Sigma_theta)
Q <- E$vectors
L <- diag(sqrt(E$values))

tseq <- seq(0, 2*pi, length.out=400)
circle <- rbind(cos(tseq), sin(tseq))

ellipse <- matrix(theta_hat, nrow=2, ncol=length(tseq)) +
  sqrt(c/n) * Q %*% L %*% circle

# Gráfica de la elipse
plot(ellipse[1,], ellipse[2,], type="l",
     xlab="mu3 - mu2", ylab="mu5 - mu4",
     main="Elipse T^2 95% para los aumentos")
points(theta_hat[1], theta_hat[2], pch=19)

# ---------------------------------------------------------
# 5) Inciso (d): Intervalos Bonferroni
# ---------------------------------------------------------

m <- 7  # 4 medias + 3 aumentos

tcrit <- qt(1 - alpha/(2*m), df = n-1)
tcrit

# Bonferroni para medias
half_means_B <- tcrit * sqrt(diag(S)/n)

IC_B_means <- cbind(
  Inferior = xbar - half_means_B,
  Superior = xbar + half_means_B
)

rownames(IC_B_means) <- colnames(X)
IC_B_means

# Bonferroni para aumentos
var_inc <- diag(C %*% S %*% t(C)) / n
half_inc_B <- tcrit * sqrt(var_inc)

IC_B_inc <- cbind(
  Inferior = est - half_inc_B,
  Superior = est + half_inc_B
)

rownames(IC_B_inc) <- c("mu3-mu2", "mu4-mu3", "mu5-mu4")
IC_B_inc



