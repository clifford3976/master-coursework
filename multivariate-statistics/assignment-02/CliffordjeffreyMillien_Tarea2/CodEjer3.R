############################################################
# Ejercicio 3 - Estadística Multivariada (Tarea 2)
# Datos: datos_radiacion.xlsx
# Objetivo:
# (a) Elipse de confianza 95% para mu (con x1,x2 transformadas)
# (b) Verificar si mu' = (0.562, 0.589) está dentro de la elipse
# (c) Eigenvalores/eigenvectores de S + elipse con ejes principales
# (d) Prueba H0: mu = (0.55, 0.60) con alpha = 0.05 y punto mu0 en la elipse
############################################################

# 0) Librería para leer archivos Excel
library(readxl)

# 1) Cargar el dataset (ajusta la ruta si cambias de carpeta)
datos <- read_excel("C:/Users/Usuario/OneDrive - Universidad Católica Nordestana (UCNE)/Escritorio/Estadistica Multivariada/datos_radiacion.xlsx")

# 1.1) Verificación rápida: dimensiones, nombres y primeras filas
dim(datos)     # debe dar 42 2
names(datos)   # nombres de columnas
head(datos)    # primeras observaciones

# 2) Transformación solicitada por el ejercicio (raíz cuarta)
x1 <- (datos[[1]])^(1/4)
x2 <- (datos[[2]])^(1/4)

# 2.1) Formar la matriz de datos transformados X = [x1 x2]
X <- cbind(x1, x2)

# 2.2) Tamaño de muestra y dimensión
n <- nrow(X)   # n = 42
p <- ncol(X)   # p = 2

# 3) Calcular media muestral y matriz de covarianzas muestral
xbar <- colMeans(X) 
S <- cov(X)          

# 3.1) Mostrar resultados
xbar
S

# 4) Inciso (a): constante crítica de la elipse 95%
alpha <- 0.05
c <- (p * (n - 1) / (n - p)) * qf(1 - alpha, p, n - p)
c 

# 5) Construcción de la elipse (parametrización usando eigen de S)
E <- eigen(S)                 
Q <- E$vectors               
L <- diag(sqrt(E$values))      

tseq <- seq(0, 2*pi, length.out = 400)  
circle <- rbind(cos(tseq), sin(tseq))    

# 5.1) Puntos de la elipse (matriz 2 x 400)
ellipse <- matrix(xbar, nrow = 2, ncol = length(tseq)) +
  sqrt(c/n) * Q %*% L %*% circle

# 5.2) Gráfica del inciso (a): elipse + media muestral (centro)
plot(ellipse[1,], ellipse[2,], type = "l",
     xlab = expression(x[1]),
     ylab = expression(x[2]),
     main = "Elipse de confianza 95% para mu")
points(xbar[1], xbar[2], pch = 19)  # punto negro = xbar


# 6) Inciso (b): verificar si mu' está dentro de la región
mu_prime <- c(0.562, 0.589)

# 6.1) Calcular T^2(mu')
T2_muprime <- as.numeric(n * t(xbar - mu_prime) %*% solve(S) %*% (xbar - mu_prime))
T2_muprime

T2_muprime <= c

# 6.3) Agregar mu' a la gráfica (cruz) para visualizar
points(mu_prime[1], mu_prime[2], pch = 4, cex = 1.4)
text(mu_prime[1], mu_prime[2], labels = "mu'", pos = 4)

# 7) Inciso (c): eigenvalores y eigenvectores de S
E <- eigen(S)
E$values 
E$vectors 

lambda <- E$values
Q <- E$vectors
lambda
Q

a <- sqrt((c/n) * lambda)
a

# 8) Inciso (c): gráfica de la elipse con ejes principales
E <- eigen(S)
lambda <- E$values
Q <- E$vectors

# 8.1) Semiejes
a <- sqrt((c/n) * lambda)

# 8.2) Elipse
tseq <- seq(0, 2*pi, length.out = 400)
circle <- rbind(cos(tseq), sin(tseq))
L <- diag(sqrt(lambda))

ellipse <- matrix(xbar, nrow = 2, ncol = length(tseq)) +
  sqrt(c/n) * Q %*% L %*% circle

# 8.3) Dibujar elipse + centro
plot(ellipse[1,], ellipse[2,], type = "l",
     xlab = expression(x[1]), ylab = expression(x[2]),
     main = "Elipse de confianza 95% para mu (ejes principales)")
points(xbar[1], xbar[2], pch = 19)

# 8.4) Dibujar ejes principales (centrados en xbar)
v1 <- Q[, 1]  # dirección del primer eje
segments(xbar[1] - a[1]*v1[1], xbar[2] - a[1]*v1[2],
         xbar[1] + a[1]*v1[1], xbar[2] + a[1]*v1[2])

v2 <- Q[, 2]  # dirección del segundo eje
segments(xbar[1] - a[2]*v2[1], xbar[2] - a[2]*v2[2],
         xbar[1] + a[2]*v2[1], xbar[2] + a[2]*v2[2])

legend("topleft",
       legend = c("Elipse 95%", "xbar", "Ejes principales"),
       lty = c(1, NA, 1),
       pch = c(NA, 19, NA),
       bty = "n")


# 9) Inciso (d): prueba H0: mu = (0.55, 0.60) con alpha = 0.05
mu0 <- c(0.55, 0.60)

# 9.1) Calcular T^2(mu0)
T2_mu0 <- as.numeric(n * t(xbar - mu0) %*% solve(S) %*% (xbar - mu0))
T2_mu0

# 9.2) Decisión por región (TRUE => está dentro => NO se rechaza)
T2_mu0 <= c


points(mu0[1], mu0[2], pch = 17, cex = 1.3)
text(mu0[1], mu0[2], labels = "mu0", pos = 4)


############################################################
# -------------------------------
# Ejercicio 4
# -------------------------------

# (a) a = S^{-1}(xbar - mu0)
d <- xbar - mu0
a_vec <- solve(S) %*% d
a_vec

# (b) Verificar t^2 = T^2 usando z = a'X
z <- as.numeric(X %*% a_vec)
mu0_z <- as.numeric(t(a_vec) %*% mu0)

t_stat <- sqrt(n) * (mean(z) - mu0_z) / sd(z)
t2 <- t_stat^2

t_stat
t2

# Comparar con el T^2 del Ejercicio 3(d)
T2_mu0
t2 - T2_mu0


