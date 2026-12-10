# Inciso (a): Matriz de datos binarios

datos <- matrix(
  c(
    1, 1, 0, 0, 1, 1,  # Leon
    1, 1, 1, 0, 0, 1,  # Jirafa
    1, 0, 0, 1, 0, 1,  # Vaca
    1, 0, 0, 1, 0, 1,  # Oveja
    1, 0, 0, 0, 1, 1,  # Gato domestico
    0, 0, 0, 0, 0, 0   # Hombre
  ),
  nrow = 6,
  byrow = TRUE
)

rownames(datos) <- c("Leon", "Jirafa", "Vaca", "Oveja", "Gato_domestico", "Hombre")

colnames(datos) <- c(
  "X1_cola",
  "X2_salvaje",
  "X3_cuello_largo",
  "X4_granja",
  "X5_carnivoro",
  "X6_4_patas"
)

datos


# Inciso (b): Coeficientes de similaridad y matrices de distancia

# Numero de individuos
n <- nrow(datos)

# Matrices vacias para guardar las similaridades
S_sokal <- matrix(0, nrow = n, ncol = n)
S_jaccard <- matrix(0, nrow = n, ncol = n)

# Nombres de filas y columnas
rownames(S_sokal) <- rownames(datos)
colnames(S_sokal) <- rownames(datos)

rownames(S_jaccard) <- rownames(datos)
colnames(S_jaccard) <- rownames(datos)

# Calculo de los coeficientes para cada par de individuos
for (i in 1:n) {
  for (k in 1:n) {
    
    a <- sum(datos[i, ] == 1 & datos[k, ] == 1)
    b <- sum(datos[i, ] == 0 & datos[k, ] == 1)
    c <- sum(datos[i, ] == 1 & datos[k, ] == 0)
    d <- sum(datos[i, ] == 0 & datos[k, ] == 0)
    
    # Sokal-Michener
    S_sokal[i, k] <- (a + d) / (a + b + c + d)
    
    # Jaccard
    if ((a + b + c) == 0) {
      S_jaccard[i, k] <- 0
    } else {
      S_jaccard[i, k] <- a / (a + b + c)
    }
  }
}

# Mostrar matrices de similaridad
S_sokal
S_jaccard

# Matriz de unos
J <- matrix(1, nrow = n, ncol = n)

rownames(J) <- rownames(datos)
colnames(J) <- rownames(datos)

# Matrices de distancias al cuadrado
D2_sokal <- 2 * (J - S_sokal)
D2_jaccard <- 2 * (J - S_jaccard)

# Matrices de distancias
D_sokal <- sqrt(D2_sokal)
D_jaccard <- sqrt(D2_jaccard)

# Nombres
rownames(D_sokal) <- rownames(datos)
colnames(D_sokal) <- rownames(datos)

rownames(D_jaccard) <- rownames(datos)
colnames(D_jaccard) <- rownames(datos)

# Mostrar matrices de distancias
D_sokal
D_jaccard

# Graficas para ilustrar las matrices del inciso (b)


library(corrplot)

# Similaridad Sokal-Michener
corrplot(
  S_sokal,
  method = "color",
  type = "full",
  addCoef.col = "black",
  tl.col = "black",
  tl.srt = 45,
  number.cex = 0.7,
  main = "Similaridad de Sokal-Michener",
  mar = c(0, 0, 2, 0)
)

# Similaridad Jaccard
corrplot(
  S_jaccard,
  method = "color",
  type = "full",
  addCoef.col = "black",
  tl.col = "black",
  tl.srt = 45,
  number.cex = 0.7,
  main = "Similaridad de Jaccard",
  mar = c(0, 0, 2, 0)
)

# Distancia Sokal-Michener
corrplot(
  D_sokal,
  method = "color",
  type = "full",
  addCoef.col = "black",
  tl.col = "black",
  tl.srt = 45,
  number.cex = 0.7,
  is.corr = FALSE,
  main = "Distancia asociada a Sokal-Michener",
  mar = c(0, 0, 2, 0)
)

# Distancia Jaccard
corrplot(
  D_jaccard,
  method = "color",
  type = "full",
  addCoef.col = "black",
  tl.col = "black",
  tl.srt = 45,
  number.cex = 0.7,
  is.corr = FALSE,
  main = "Distancia asociada a Jaccard",
  mar = c(0, 0, 2, 0)
)

# Ejercicio 2 - Inciso (a)

# MDS clasico con la matriz de distancias de Sokal-Michener
mds_sokal <- cmdscale(D_sokal, k = 2, eig = TRUE, add = FALSE, x.ret = TRUE)

# Coordenadas principales
coord_sokal <- mds_sokal$points

# Nombres de los individuos
rownames(coord_sokal) <- rownames(datos)

# Mostrar coordenadas
coord_sokal

# Valores propios
mds_sokal$eig

# Bondad de ajuste
mds_sokal$GOF

# Grafica de la configuracion en coordenadas principales
plot(
  coord_sokal[, 1],
  coord_sokal[, 2],
  type = "n",
  xlab = "Dim 1",
  ylab = "Dim 2",
  main = "Coordenadas principales usando Sokal-Michener"
)

text(
  coord_sokal[, 1],
  coord_sokal[, 2],
  labels = rownames(coord_sokal),
  cex = 0.8
)

abline(h = 0, v = 0, lty = 2)

#Inciso (b) Agregar el elefante usando interpolacion de Gower


# Vector binario del elefante
elefante <- c(1, 1, 0, 0, 0, 1)

# Funcion para calcular similaridad de Sokal-Michener
sokal_fun <- function(x, y) {
  a <- sum(x == 1 & y == 1)
  d <- sum(x == 0 & y == 0)
  p <- length(x)
  return((a + d) / p)
}

# Similaridades del elefante con los individuos originales
S_elefante <- numeric(n)

for (i in 1:n) {
  S_elefante[i] <- sokal_fun(elefante, datos[i, ])
}

names(S_elefante) <- rownames(datos)

S_elefante

# Distancias cuadradas del elefante a los individuos originales
d_elefante <- 2 * (1 - S_elefante)

d_elefante

# Vector b = diagonal de B
B <- mds_sokal$x
b <- diag(B)

b

# Valores propios positivos usados en la configuracion de 2 dimensiones
lambda <- mds_sokal$eig[1:2]

lambda

# Coordenadas principales originales
X <- coord_sokal

X

# Formula de interpolacion de Gower:
# x_{n+1} = 1/2 Lambda^{-1} X' (b - d)

x_elefante <- 0.5 * diag(1 / lambda) %*% t(X) %*% (b - d_elefante)

x_elefante

# Pasar a vector con nombres
x_elefante <- as.numeric(x_elefante)
names(x_elefante) <- c("Dim1", "Dim2")

x_elefante

# Agregar el elefante a la configuracion para graficar
coord_con_elefante <- rbind(coord_sokal, Elefante = x_elefante)

coord_con_elefante

# Grafica con el elefante añadido
plot(
  coord_con_elefante[, 1],
  coord_con_elefante[, 2],
  type = "n",
  xlab = "Dim 1",
  ylab = "Dim 2",
  main = "Coordenadas principales con elefante añadido"
)

text(
  coord_con_elefante[, 1],
  coord_con_elefante[, 2],
  labels = rownames(coord_con_elefante),
  cex = 0.8
)

abline(h = 0, v = 0, lty = 2)