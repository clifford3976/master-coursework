# Ejercicio 4

set.seed(123)

# Tamaño de muestra
n <- 1000

# Matriz de cargas L (5x2)
L <- matrix(c(
  0.9,  0.05,
  0.8,  0.3,
  0.2,  0.95,
  0.3,  0.9,
  0.7,  0.15
), nrow = 5, byrow = TRUE)

# Matriz Psi
Psi <- diag(c(0.2, 0.3, 0.1, 0.2, 0.3))


# Generar datos

# Factores F ~ N(0, I)
F <- matrix(rnorm(n * 2), n, 2)

# Errores epsilon ~ N(0, Psi)
E <- matrix(0, n, 5)
for(i in 1:5){
  E[, i] <- rnorm(n, mean = 0, sd = sqrt(Psi[i,i]))
}

# Generar X
X <- F %*% t(L) + E

# Estimación por máxima verosimilitud

res <- factanal(X, factors = 2)

res