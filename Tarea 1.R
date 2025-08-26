set.seed(123)
datos <- data.frame(
  Edad = rnorm(100, mean = 30, sd = 5),
  Altura = rnorm(100, mean = 165, sd = 10),
  Peso = rnorm(100, mean = 70, sd = 12),
  Ingresos = rnorm(100, mean = 1500, sd = 300),
  HorasEstudio = rnorm(100, mean = 20, sd = 4),
  NotaFinal = rnorm(100, mean = 14, sd = 2)
)

# Función para calcular el cv
cv <- function(x) {
  (sd(x) / mean(x)) * 100
}

# Calcular el CV para cada variable
cv_resultados <- sapply(datos, cv)

# Resumen con media, desviación estándar y CV
resumen <- data.frame(
  Variable = colnames(datos),
  Media = round(sapply(datos, mean), 2),
  DesvEstandar = round(sapply(datos, sd), 2),
  CV = round(cv_resultados, 2)
)

print(resumen)

# Gráfico del coeficiente de variación
library(ggplot2)

ggplot(resumen, aes(x = Variable, y = CV, fill = Variable)) +
  geom_bar(stat = "identity") +
  labs(title = "Coeficiente de Variación", y = "CV (%)", x = "") +
  theme_minimal()

