# Ejercicio 3

library(ca)

# Cargar datos sin encabezado
datos <- read.csv("C:/Users/Usuario/OneDrive - Universidad Católica Nordestana (UCNE)/Escritorio/uscrime.csv",
                  header = FALSE)

# Nombrar columnas
colnames(datos) <- c("Estado", "Area", "Poblacion",
                     "Murder", "Rape", "Robbery", "Assault",
                     "Burglary", "Larceny", "Auto_theft",
                     "Region", "Division")

# Ver datos
head(datos)

# Tabla de crímenes: filas = estados, columnas = tipos de crimen
tabla_crimen <- datos[, c("Murder", "Rape", "Robbery", "Assault",
                          "Burglary", "Larceny", "Auto_theft")]

rownames(tabla_crimen) <- datos$Estado

# Análisis de correspondencia
corres <- ca(tabla_crimen)

# Resumen general
summary(corres)

# Valores propios e inercias
corres

# Coordenadas de estados
Cr <- corres$rowcoord
Cr[, 1:3]

# Coordenadas de tipos de crimen
Cc <- corres$colcoord
Cc[, 1:3]

# Regiones de cada estado
regiones <- data.frame(
  Estado = datos$Estado,
  Region = datos$Region
)

regiones

# Graficas de estados con región
plot(Cr[,1], Cr[,2],
     xlab = "Dimensión 1",
     ylab = "Dimensión 2",
     main = "Estados según tipos de crimen",
     type = "n")

text(Cr[,1], Cr[,2],
     labels = datos$Estado,
     col = datos$Region)

abline(h = 0, lty = 2)
abline(v = 0, lty = 2)

# Agrupar por región
tabla_region <- aggregate(
  datos[, c("Murder", "Rape", "Robbery", "Assault",
            "Burglary", "Larceny", "Auto_theft")],
  by = list(Region = datos$Region),
  FUN = sum
)

tabla_region

# Usar regiones como nombres de fila
rownames(tabla_region) <- paste0("Region_", tabla_region$Region)

# Eliminar columna Region
tabla_region <- tabla_region[, -1]

tabla_region

# Análisis de correspondencia
corres_region <- ca(tabla_region)

corres_region
summary(corres_region)

# Coordenadas
Cr <- corres_region$rowcoord
Cc <- corres_region$colcoord

# Gráfica
plot(Cr[,1], Cr[,2],
     type = "n",
     xlab = "Dimensión 1",
     ylab = "Dimensión 2",
     main = "Regiones y tipos de crimen")

text(Cr[,1], Cr[,2],
     labels = rownames(Cr),
     col = "blue")

text(Cc[,1], Cc[,2],
     labels = rownames(Cc),
     col = "red")