# Ejercicio 2

# Inciso a)

# Matriz de correlaciones R
R <- matrix(c(
  1,    0.69, 0.28, 0.35,
  0.69, 1,    0.255, 0.195,
  0.28, 0.255, 1,    0.61,
  0.35, 0.195, 0.61, 1
), nrow = 4, byrow = TRUE)

# Ver la matriz
R

# Valores y vectores propios
eig <- eigen(R)

eig$values      # valores propios
eig$vectors     # vectores propios

# Inciso c)

# Modelo con m = 2
m2 <- 2
L2 <- vectores[, 1:m2] %*% diag(sqrt(valores[1:m2]))

h2_m2 <- rowSums(L2^2)
porc_m2 <- h2_m2 * 100

L2
h2_m2
porc_m2

# Modelo con m = 3
m3 <- 3
L3 <- vectores[, 1:m3] %*% diag(sqrt(valores[1:m3]))

h2_m3 <- rowSums(L3^2)
porc_m3 <- h2_m3 * 100

L3
h2_m3
porc_m3
















