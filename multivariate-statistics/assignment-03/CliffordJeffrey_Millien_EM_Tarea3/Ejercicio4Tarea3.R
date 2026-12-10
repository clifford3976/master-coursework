#Cargar dataset
wine <- read_csv("C:/Users/Usuario/OneDrive - Universidad Católica Nordestana (UCNE)/Escritorio/wine.csv")
wine <- read.csv(text = gsub('"','', wine$X1), header = FALSE)
dim(wine)
head(wine)

#Cambiar nombre de las variables
colnames(wine) <- c(
  "Class",
  "Alcohol",
  "Malic",
  "Ash",
  "Alcalinity",
  "Magnesium",
  "Phenols",
  "Flavanoids",
  "NonflavanoidPhenols",
  "Proanthocyanins",
  "ColorIntensity",
  "Hue",
  "OD280_OD315",
  "Proline"
)

#Tipos de vino
table(wine$Class)

#Libreria
library(MASS)

#Construir modelo
lda_model <- lda(as.factor(Class) ~ ., data = wine)
lda_model

#Calcular Valores discriminantes
lda_pred <- predict(lda_model)

#ver coordenadas
head(lda_pred$x)

#Graficar Espacio Discriminante
plot(lda_pred$x,
     col = wine$Class,
     pch = 19,
     xlab = "LD1",
     ylab = "LD2",
     main = "Espacio discriminante de los vinos")

legend("topright",
       legend = c("Clase 1","Clase 2","Clase 3"),
       col = 1:3,
       pch = 19)

#Prediccion del modelo
pred <- predict(lda_model)
table(Real = wine$Class, Predicho = pred$class)

#Calcular precision
mean(pred$class == wine$Class)

#Validacion Cruzada
lda_cv <- lda(as.factor(Class) ~ ., data = wine, CV = TRUE)
table(Real = wine$Class, Predicho = lda_cv$class)

#Calcular precision
mean(lda_cv$class == wine$Class)

#Dividir datos 70/30
set.seed(123)
train_index <- sample(1:nrow(wine), 0.7*nrow(wine))
train <- wine[train_index, ]
test <- wine[-train_index, ]

#Entrenar modelo
lda_train <- lda(as.factor(Class) ~ ., data = train)

#Prediccion de nuevos datos
pred_test <- predict(lda_train, test)
table(Real = test$Class, Predicho = pred_test$class)

#Precision
mean(pred_test$class == test$Class)