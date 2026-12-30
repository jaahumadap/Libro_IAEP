# Práctica 5: un depredador de frijoles y lentejas
# Introducción a la Ecología de Poblaciones, Jorge A. Ahumada
#
# Ejecute el código línea por línea. Donde vea ___ hay que escribir el código que falta.
# Las respuestas están en la página de la práctica.


# El experimento --------------------------------------------------------


# El experimento en la pantalla -----------------------------------------

# Pregunta 1. Consiga datos para 5, 10, 15, 20, 25, 40 y 60 presas. ¿Cómo se ve la
# gráfica? ¿Qué sucede si el tiempo de manipulación es más corto?


# Los datos -------------------------------------------------------------

library(ggplot2)

# tiempo de manipulación en segundos, 15 medidas
tiempos <- c(2.2, 2.5, 2.1, 2.9, 2.5, 2.2, 2.5, 2.6,
             2.6, 2.3, 2.9, 2.5, 2.2, 1.7, 2.7)
h <- mean(tiempos)
h

# presas en el cuadrado y presas capturadas en un minuto
V <- c(5, 5, 10, 10, 15, 15, 20, 20, 25, 25)
capturas <- c(3, 3, 5, 6, 8, 7, 9, 9, 10, 11)
# presas capturadas por segundo
n <- capturas / 60


# La tasa de encuentro --------------------------------------------------

ajuste <- nls(n ~ ___, start = list(alfa = 0.01))
alfa <- coef(ajuste)
alfa

curva <- data.frame(V = seq(0, 200, by = 1))
curva$n <- alfa * curva$V / (1 + alfa * curva$V * h)

ggplot(curva, aes(V, 60 * n)) +
  geom_hline(yintercept = 60 / h, linetype = "22", colour = "#666666") +
  geom_line(colour = "#257de0", linewidth = 0.9) +
  geom_point(data = data.frame(V, n), size = 2) +
  labs(x = "Presas en el cuadrado (V)",
       y = "Presas capturadas por minuto")

# Pregunta 2. ¿Coincide el punto de saturación con 1/h? ¿Cuántos frijoles tendría que
# haber en el cuadrado para que el depredador consumiera la mitad de su máximo?

# Pregunta 3. Durante el minuto que dura el experimento los frijoles se van acabando, y
# sin embargo la ecuación supone que V no cambia. ¿En qué densidades es más grave este
# problema? ¿Cómo afecta la estimación de alpha? ¿Cómo se podría evitar?

# Pregunta 4. Calcule h y alpha para las lentejas. ¿Cuál de los dos parámetros cambia
# más? ¿Cómo cambia la respuesta funcional?

# Pregunta 5. ¿Qué pasa cuando los frijoles están agregados? ¿Se obtiene siempre el
# mismo resultado al repetir el experimento?

