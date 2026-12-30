# Práctica 2: crecimiento de una población
# Introducción a la Ecología de Poblaciones, Jorge A. Ahumada
#
# Ejecute el código línea por línea. Donde vea ___ hay que escribir el código que falta.
# Las respuestas están en la página de la práctica.


# Ejercicio 1: crecimiento exponencial ----------------------------------


# El modelo discreto ----------------------------------------------------

library(ggplot2)

discreto <- function(lambda, N0 = 150, tmax = 30) {
  N <- numeric(tmax + 1)
  N[1] <- N0
  for (i in 1:tmax) {
    N[i + 1] <- ___
  }
  data.frame(t = 0:tmax, N, lambda)
}
discreto(1.2)

valores <- c(2.3, 2, 1.4, 1.2, 1, 0.9, 0.5, 0.1)
d <- do.call(rbind, lapply(valores, discreto))
d$lambda <- factor(d$lambda, levels = valores)

ggplot(d, aes(t, N, colour = lambda)) +
  geom_hline(yintercept = 1, linetype = "22", colour = "#666666") +
  geom_line(linewidth = 0.8) +
  scale_y_log10(limits = c(0.01, NA), oob = scales::oob_keep) +
  coord_cartesian(ylim = c(0.01, 1e13)) +
  scale_colour_viridis_d(end = 0.85) +
  labs(x = "Generación", y = "N (escala log)",
       colour = expression(lambda)) +
  theme(legend.position = "right")

# Pregunta 1. ¿Cuál es el tamaño de la población después de 20 generaciones si
# lambda=1.2? ¿Cuáles son las unidades de lambda?

# Pregunta 2. Presencie con tristeza la extinción de la población, cada vez más rápida a
# medida que lambda se acerca a 0. Calcule en qué generación queda menos de un individuo
# cuando lambda es igual a 0.9, 0.5 y 0.1. ¿Qué tendencia muestran estos datos?


# El modelo continuo ----------------------------------------------------

r <- 0.2
t <- seq(0, 20, by = 0.1)
N <- 10 * exp(r * t)

cuatro <- rbind(
  data.frame(x = t, y = N,         g = "(a) N contra t"),
  data.frame(x = t, y = log(N),    g = "(b) ln(N) contra t"),
  data.frame(x = N, y = r * N,     g = "(c) dN/dt contra N"),
  data.frame(x = N, y = r * N / N, g = "(d) (dN/dt)/N contra N"))

ggplot(cuatro, aes(x, y)) +
  geom_line(colour = "#257de0", linewidth = 0.9) +
  facet_wrap(~g, scales = "free") +
  labs(x = NULL, y = NULL)

# Pregunta 3. ¿Cuál es la pendiente de las gráficas (b) y (c)? ¿Cuál es el significado
# biológico de (dN/dt)/N y qué está diciendo la gráfica (d)?

# Pregunta 4. Cambie el valor de r a 0.5, 0.8 y 1.0, y después a 0, -0.01, -0.1, -0.5 y
# -1.0. ¿Qué cambia en cada una de las cuatro gráficas?


# Ejercicio 2: crecimiento logístico ------------------------------------


# El modelo continuo ----------------------------------------------------

# Pregunta 5. ¿Cómo difiere el modelo logístico del exponencial en la gráfica de la
# derecha? Experimente con varios valores de r y de K. ¿Cuál de los dos parámetros
# cambia el tamaño final de la población? ¿Qué pasa si la población comienza por encima
# de K?


# El modelo con retraso de tiempo ---------------------------------------

retraso <- function(r, tau = 2, K = 100, N0 = 10, tmax = 60) {
  # duración de cada paso
  dt <- 0.01
  # número de pasos que dura el retraso
  k <- tau / dt
  N <- numeric(tmax / dt + 1)
  N[1] <- N0
  for (i in 1:(tmax / dt)) {
    antes <- if (i > k) N[i - k] else N0
    N[i + 1] <- N[i] + dt * r * N[i] * (1 - antes / K)
  }
  data.frame(t = seq(0, tmax, by = dt), N, r = paste("r =", r))
}

valores <- c(0.15, 0.25, 0.35, 0.5, 0.75, 0.9)
d <- do.call(rbind, lapply(valores, retraso))

ggplot(d, aes(t, N)) +
  geom_hline(yintercept = 100, linetype = "22", colour = "#666666") +
  geom_line(colour = "#257de0", linewidth = 0.8) +
  facet_wrap(~r) +
  labs(x = "Tiempo", y = "N")

# Pregunta 6. ¿Qué sucede con la dinámica de la población al aumentar r? Calcule rtau en
# cada caso y compare sus resultados con los límites que se dan en el capítulo 4. ¿Qué
# sucede con r=0.5 si el retraso es de 4 unidades en vez de 2?


# El modelo discreto ----------------------------------------------------

# Pregunta 7. ¿Qué pasa con el comportamiento dinámico de este modelo? Al salir de su
# estupor, explore los cambios que suceden entre r=2.4 y r=2.6, y después entre r=2.8 y
# r=2.85.

logistico <- function(N0, r = 2.75, K = 100, tmax = 30) {
  N <- numeric(tmax + 1)
  N[1] <- N0
  for (i in 1:tmax) {
    N[i + 1] <- ___
  }
  data.frame(t = 0:tmax, N, N0 = factor(N0))
}

d <- do.call(rbind, lapply(c(5, 6, 7, 10), logistico))

ggplot(d, aes(t, N)) +
  geom_line(colour = "#257de0", linewidth = 0.6) +
  geom_point(colour = "#257de0", size = 1.2) +
  facet_wrap(~N0, labeller = label_bquote(N[0] == .(as.character(N0)))) +
  labs(x = "Tiempo", y = "N")

# Pregunta 8. No, el computador no se dañó. ¿Ante qué tipo de proceso estamos? Si estas
# fueran poblaciones naturales y usted pudiera contar los individuos con un error de uno
# o dos, ¿podría predecir el tamaño de la población dentro de 30 años?

