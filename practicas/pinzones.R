# Práctica 3: los pinzones de Galápagos
# Introducción a la Ecología de Poblaciones, Jorge A. Ahumada
#
# Ejecute el código línea por línea. Donde vea ___ hay que escribir el código que falta.
# Las respuestas están en la página de la práctica.


# Los datos -------------------------------------------------------------

library(ggplot2)

edad <- 0:11
# hembras vivas
a <- c(90, 39, 33, 30, 29, 27, 16, 8, 5, 5, 3, 2)
# crías por hembra
b <- c(0, 0.051, 0.667, 1.5, 0.655, 5.5,
       0.687, 0, 0, 2.2, 0, 0)


# Paso 1: los parámetros de la matriz -----------------------------------

# probabilidad de llegar vivo a la edad x
l <- ___
# probabilidad de pasar a la siguiente clase
P <- c(a[-1] / a[-12], 0)
# fertilidad neta
f <- b * P
round(data.frame(edad, a, b, l, P, f), 3)

# Pregunta 1. ¿A qué edad es más probable que muera un pinzón? ¿Cuál fue el año en el
# que las hembras de esta cohorte tuvieron más crías?


# Paso 2: la matriz de Leslie -------------------------------------------

leslie <- function(f, P) {
  A <- matrix(0, nrow = 12, ncol = 12,
              dimnames = list(1:12, 1:12))
  # primera fila: fertilidades
  A[1, ] <- f
  # sub-diagonal: probabilidades de transición
  A[cbind(2:12, 1:11)] <- P[1:11]
  A
}

A <- leslie(f, P)
round(A, 2)


# Paso 3: el crecimiento de la población --------------------------------

# 12 clases (filas) y años 0 a 50 (columnas)
N <- matrix(0, nrow = 12, ncol = 51)
# 10 individuos en cada clase
N[, 1] <- 10
for (t in 1:50) {
  N[, t + 1] <- ___
}

datos <- data.frame(tiempo = rep(0:50, each = 12),
                    clase = rep(1:12, 51),
                    n = as.vector(N))

ggplot(datos, aes(tiempo, n, group = clase, colour = clase)) +
  geom_line(linewidth = 0.8) +
  scale_y_log10() +
  scale_colour_gradient(low = "#8fc1f7", high = "#0b3d78",
                        breaks = c(1, 4, 8, 12)) +
  labs(x = "Tiempo (años)", colour = "Clase",
       y = "Número de individuos (escala log)")


# Paso 4: la tasa finita de aumento -------------------------------------

# tamaño de la población en cada año
total  <- colSums(N)
lambda <- total[2:51] / total[1:50]

ggplot(data.frame(tiempo = 1:50, lambda),
       aes(tiempo, lambda)) +
  geom_line(colour = "#257de0", linewidth = 0.8) +
  geom_point(colour = "#257de0", size = 1.8) +
  labs(x = "Tiempo (años)", y = expression(lambda))

lambda[50]

max(Re(eigen(A)$values))

estable <- 100 * N[, 51] / total[51]

ggplot(data.frame(clase = 1:12, estable),
       aes(clase, estable)) +
  geom_col(fill = "#257de0", width = 0.7) +
  scale_x_continuous(breaks = 1:12) +
  labs(x = "Clase de edad", y = "Individuos (%)")

# Pregunta 2. Cambie los valores iniciales en el paso 3, por ejemplo comenzando con 5
# individuos en cada clase, o con 100 individuos en la clase 1 y ninguno en las demás.
# ¿Cómo afecta esto a lambda? ¿Cómo afecta a la distribución de edad estable?


# Paso 5: el mismo cálculo a partir de la tabla de vida -----------------

lotka <- function(lambda) sum(___) - 1
uniroot(lotka, c(0.5, 2), tol = 1e-8)$root

# Pregunta 3. ¿A qué se debe la diferencia? ¿Cuál de los dos valores es el correcto?
# Ayuda: revise la definición de F en el capítulo 5 y piense en una hembra de la clase
# 1. ¿Qué edad tendrá cuando se reproduzca, si sobrevive hasta el próximo año?


# Paso 6: ¿y si no hubiera llegado El Niño? -----------------------------

# Pregunta 4. Supongamos que 1983 hubiera sido un año parecido a 1982, con 0.655 crías
# por hembra. Calcule de nuevo lambda utilizando la matriz corregida. ¿Cuánto depende el
# crecimiento de esta población de un solo año?

# Pregunta 5. Con la matriz corregida, ¿hasta qué valor tendría que bajar la
# probabilidad de sobrevivir el primer año (P1) para que la población dejara de crecer?
# Pruebe con diferentes valores hasta que lambda sea igual a uno.

