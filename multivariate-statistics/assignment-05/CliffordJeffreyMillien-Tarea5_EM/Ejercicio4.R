# Ejercicio 4 - Inciso (a)
# Distancias de Bhattacharyya entre poblaciones


poblaciones <- read.csv("C:/Users/Usuario/OneDrive - Universidad Católica Nordestana (UCNE)/Escritorio/poblaciones_grupos_sanguineos.csv", header = TRUE)

# Extraer solo las proporciones
P <- as.matrix(poblaciones[, -1])

# Asignar nombres de poblaciones
rownames(P) <- poblaciones$Poblacion

# Verificar que cada fila suma 1
rowSums(P)

# Funcion para calcular distancia de Bhattacharyya
dist_bhattacharyya <- function(p, q) {
  coef <- sum(sqrt(p * q))
  d2 <- acos(coef)
  d <- sqrt(d2)
  return(d)
}

# Numero de poblaciones
n <- nrow(P)

# Crear matriz vacia de distancias
D_bhatta <- matrix(0, nrow = n, ncol = n)

rownames(D_bhatta) <- rownames(P)
colnames(D_bhatta) <- rownames(P)

# Calcular distancias para cada par de poblaciones
for (i in 1:n) {
  for (j in 1:n) {
    D_bhatta[i, j] <- dist_bhattacharyya(P[i, ], P[j, ])
  }
}

# Mostrar matriz de distancias redondeada
round(D_bhatta, 4)

# Inciso (b)
# MDS clásico usando distancias de Bhattacharyya

# Convertir matriz a objeto dist
dist_bhatta <- as.dist(D_bhatta)

# MDS clásico
mds_bhatta <- cmdscale(
  dist_bhatta,
  k = 2,
  eig = TRUE
)

# Coordenadas principales
coord_bhatta <- as.data.frame(mds_bhatta$points)

# Renombrar columnas
colnames(coord_bhatta) <- c("Dim1", "Dim2")

# Agregar nombres
coord_bhatta$Poblacion <- rownames(D_bhatta)

# Reordenar
coord_bhatta <- coord_bhatta[, c("Poblacion", "Dim1", "Dim2")]

# Ver coordenadas
coord_bhatta

# Valores propios
eigen_bhatta <- mds_bhatta$eig
eigen_bhatta

# Mantener positivos
eigen_pos <- eigen_bhatta[eigen_bhatta > 0]

# Porcentaje explicado
var_dim1 <- eigen_pos[1] / sum(eigen_pos) * 100
var_dim2 <- eigen_pos[2] / sum(eigen_pos) * 100
var_total <- (eigen_pos[1] + eigen_pos[2]) / sum(eigen_pos) * 100

# Mostrar resultados
var_dim1
var_dim2
var_total

# Grafica
plot(
  coord_bhatta$Dim1,
  coord_bhatta$Dim2,
  type = "n",
  xlab = "Dimensión 1",
  ylab = "Dimensión 2",
  main = "MDS clásico usando distancia de Bhattacharyya"
)

text(
  coord_bhatta$Dim1,
  coord_bhatta$Dim2,
  labels = coord_bhatta$Poblacion,
  cex = 0.9
)

abline(h = 0, v = 0, lty = 2)


# Scree plot de valores propios
plot(
  eigen_pos,
  type = "b",
  xlab = "Dimensión",
  ylab = "Valor propio",
  main = "Scree plot de valores propios"
)

abline(v = 2, lty = 2)


# Inciso (d)
# MDS por mínimos cuadrados usando SMACOF , Transformaciones: ratio, interval y ordinal

library(smacof)

# Matriz de distancias de Bhattacharyya
delta_bhatta <- D_bhatta

# Configuración inicial: solución clásica
init_clasica <- as.matrix(coord_bhatta[, c("Dim1", "Dim2")])

rownames(init_clasica) <- coord_bhatta$Poblacion

# Modelo 1: transformación ratio
mds_ratio <- smacofSym(
  delta_bhatta,
  ndim = 2,
  type = "ratio",
  init = init_clasica,
  itmax = 1000,
  eps = 1e-06
)


# Modelo 2: transformación interval

mds_interval <- smacofSym(
  delta_bhatta,
  ndim = 2,
  type = "interval",
  init = init_clasica,
  itmax = 1000,
  eps = 1e-06
)

# Modelo 3: transformación ordinal

mds_ordinal <- smacofSym(
  delta_bhatta,
  ndim = 2,
  type = "ordinal",
  init = init_clasica,
  itmax = 1000,
  eps = 1e-06
)

# Ver resumen de cada modelo
summary(mds_ratio)
summary(mds_interval)
summary(mds_ordinal)

# Stress de cada modelo
mds_ratio$stress
mds_interval$stress
mds_ordinal$stress

# Coordenadas
coord_ratio <- mds_ratio$conf
coord_interval <- mds_interval$conf
coord_ordinal <- mds_ordinal$conf

coord_ratio
coord_interval
coord_ordinal

# Graficas de las configuraciones
plot(
  mds_ratio,
  main = "MDS SMACOF - Transformación ratio",
  xlab = "Dim 1",
  ylab = "Dim 2"
)

plot(
  mds_interval,
  main = "MDS SMACOF - Transformación interval",
  xlab = "Dim 1",
  ylab = "Dim 2"
)

plot(
  mds_ordinal,
  main = "MDS SMACOF - Transformación ordinal",
  xlab = "Dim 1",
  ylab = "Dim 2"
)

# Diagramas de Shepard para evaluar ajuste
plot(mds_ratio, plot.type = "Shepard", main = "Shepard - Ratio")
plot(mds_interval, plot.type = "Shepard", main = "Shepard - Interval")
plot(mds_ordinal, plot.type = "Shepard", main = "Shepard - Ordinal")