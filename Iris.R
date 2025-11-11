# Iris neuralnet ejercicio
# -------------------------------------------------------
# librerias de requisitos: install.packages("neuralnet"); install.packages("corrplot")
library(neuralnet)
library(corrplot)
library(readr)   # opcional si cargas desde csv, aquí usamos iris builtin

set.seed(123) # reproducibilidad

# 1) Cargar datos (usamos el dataset iris incluido en R)
data(iris)
df <- iris
head(df)

# 2) Visual/Correlación (opcional)
corr <- round(cor(df[,1:4]), 2)
corrplot(corr, method = "number", type = "upper")

# 3) One-hot encoding de la variable Species (crea columnas para cada clase)
dummies <- model.matrix(~ Species - 1, data = df)
colnames(dummies) <- c("setosa", "versicolor", "virginica")

# 4) Escalar (normalizar) las variables predictoras
predictors_scaled <- as.data.frame(scale(df[,1:4]))
# mantener nombres originales para que la fórmula sea clara
colnames(predictors_scaled) <- colnames(df)[1:4]

# 5) Construir dataframe final para la red
data_nn <- cbind(predictors_scaled, dummies)
head(data_nn)

# 6) Dividir en train/test (70%/30%)
n <- nrow(data_nn)
train_idx <- sample(1:n, size = round(0.7 * n), replace = FALSE)
train <- data_nn[train_idx, ]
test  <- data_nn[-train_idx, ]

# 7) Definir fórmula con 3 salidas (cada clase es una salida binaria)
#    Species.setosa + Species.versicolor + Species.virginica ~ predictors
formula_nn <- as.formula("setosa + versicolor + virginica ~ Sepal.Length + Sepal.Width + Petal.Length + Petal.Width")

# 8) Entrenar la red neuronal
#    hidden = c(5,3) -> dos capas ocultas: 5 neuronas en primera, 3 en segunda
red <- neuralnet(formula_nn,
                 data = train,
                 hidden = c(5, 3),
                 linear.output = FALSE,   # clasificación -> FALSE
                 act.fct = "logistic",
                 stepmax = 1e6)

# Guardar modelo (opcional)
save(red, file = "c:/Modelos Entrenados/modeloIris.RData")

# 9) Visualizar la red
plot(red)

# 10) Predecir sobre el conjunto de test
# compute() necesita solo las columnas de entrada (predictors)
test_inputs <- test[, c("Sepal.Length", "Sepal.Width", "Petal.Length", "Petal.Width")]
nn_output <- compute(red, test_inputs)$net.result   # matriz nrow(test) x 3
head(nn_output)

# 11) Convertir salida de la red a clase (elegir la salida con mayor probabilidad)
predicted_idx <- apply(nn_output, 1, which.max)  # 1,2,3
actual_idx    <- apply(test[, c("setosa","versicolor","virginica")], 1, which.max)

# Mapear índices a nombres de especies
label_map <- c("setosa", "versicolor", "virginica")
predicted_labels <- label_map[predicted_idx]
actual_labels    <- label_map[actual_idx]

# 12) Matriz de confusión y accuracy
conf_matrix <- table(Predicted = predicted_labels, Actual = actual_labels)
print(conf_matrix)

accuracy <- sum(predicted_labels == actual_labels) / length(actual_labels)
cat("Accuracy on test set:", round(accuracy * 100, 2), "%\n")

# 13) Tabla de predicciones vs reales (opcional, similar a tu 'tablita')
results_table <- data.frame(
  Predicted_Probabilities = nn_output,
  Predicted = predicted_labels,
  Actual = actual_labels,
  Correct = predicted_labels == actual_labels
)
# Mostrar primeras filas
head(results_table)
