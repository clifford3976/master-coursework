# Ejercicio 3 - Inciso (a)


jugadores <- read.csv("C:/Users/Usuario/OneDrive - Universidad Católica Nordestana (UCNE)/Escritorio/jugadores_liga_2006_2007.csv", header = TRUE)

head(jugadores)
str(jugadores)


# Cargar libreria
library(cluster)

# Crear copia del dataset
jugadores_gower <- jugadores

# Convertir variables categóricas
jugadores_gower$X6 <- as.factor(jugadores_gower$X6)
jugadores_gower$X7 <- as.factor(jugadores_gower$X7)

# Verificar si todo esta bien
str(jugadores_gower)

# Calcular matriz de distancias de Gower
dist_gower <- daisy(
  jugadores_gower[, -1],  
  metric = "gower",
  type = list(symm = c(5))
)

# Mostrar resumen
dist_gower

# Convertir a matriz completa
matriz_gower <- as.matrix(dist_gower)

# Asignar nombres
rownames(matriz_gower) <- jugadores_gower$Jugador
colnames(matriz_gower) <- jugadores_gower$Jugador

# Ver primeras filas
round(matriz_gower[1:10, 1:10], 3)

#  Inciso (b)

# MDS clásico / Coordenadas principales
mds_gower <- cmdscale(
  dist_gower,
  k = 2,
  eig = TRUE
)

# Coordenadas principales
coord_gower <- as.data.frame(mds_gower$points)

# Nombres de columnas
colnames(coord_gower) <- c("Dim1", "Dim2")

# Agregar nombres de jugadores
coord_gower$Jugador <- jugadores$Jugador

# Reordenar
coord_gower <- coord_gower[, c("Jugador", "Dim1", "Dim2")]

# Ver primeras filas
head(coord_gower, 10)

# Valores propios
eigenvalues <- mds_gower$eig

# Mantener solo positivos
eigenvalues_pos <- eigenvalues[eigenvalues > 0]

# Porcentaje explicado
var_exp_dim1 <- eigenvalues_pos[1] / sum(eigenvalues_pos) * 100
var_exp_dim2 <- eigenvalues_pos[2] / sum(eigenvalues_pos) * 100
var_exp_total <- (eigenvalues_pos[1] + eigenvalues_pos[2]) / sum(eigenvalues_pos) * 100

# Mostrar resultados
var_exp_dim1
var_exp_dim2
var_exp_total

# Grafica
plot(
  coord_gower$Dim1,
  coord_gower$Dim2,
  type = "n",
  xlab = "Dimensión 1",
  ylab = "Dimensión 2",
  main = "Coordenadas principales usando distancia de Gower"
)

text(
  coord_gower$Dim1,
  coord_gower$Dim2,
  labels = coord_gower$Jugador,
  cex = 0.7
)

abline(h = 0, v = 0, lty = 2)

