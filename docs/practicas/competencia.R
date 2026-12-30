# Práctica 4: la competencia entre dos especies
# Introducción a la Ecología de Poblaciones, Jorge A. Ahumada
#
# Ejecute el código línea por línea. Donde vea ___ hay que escribir el código que falta.
# Las respuestas están en la página de la práctica.


# La simulación ---------------------------------------------------------


# Primer caso: coexistencia ---------------------------------------------

# Pregunta 1. ¿Cuál es el valor de los puntos de corte de cada isoclina con cada eje?
# Determine si las condiciones para la coexistencia se dan o no.

# Pregunta 2. Comience en diferentes sitios de la gráfica. ¿A dónde convergen todas las
# trayectorias? ¿Qué nos dice esto sobre las propiedades del equilibrio?


# Segundo caso: el resultado depende de las condiciones iniciales -------

# Pregunta 3. Inicie el sistema en muchos puntos diferentes. ¿Qué pasa con el equilibrio
# donde se cruzan las isoclinas? ¿Hay alguna línea que separe los puntos donde gana cada
# especie?


# Tercer y cuarto casos: una de las dos especies gana -------------------

# Pregunta 4. Regrese a los valores del primer caso. Cambie los parámetros del modelo
# para que siempre sea la especie 2 la que gana. Ayuda: solamente hay que cambiar un
# valor. Cerciórese de que la especie 2 gana sin importar dónde comience. Después haga
# lo mismo para que gane la especie 1.


# Quinto caso: las dos isoclinas coinciden ------------------------------

# Pregunta 5. Determine un conjunto de valores de los parámetros para los cuales las dos
# isoclinas coinciden exactamente. ¿En dónde terminan las dos poblaciones? ¿Qué factores
# afectarían la coexistencia de las dos especies en este caso?


# ¿Importa qué tan rápido crece cada especie? ---------------------------

library(ggplot2)

competencia <- function(r1, r2, N1, N2, K1 = 100, K2 = 100,
                        a21 = 0.5, a12 = 0.5, tmax = 150) {
  # duración de cada paso
  dt <- 0.05
  d <- data.frame(t = seq(0, tmax, by = dt), N1 = N1, N2 = N2)
  for (i in 1:(tmax / dt)) {
    dN1 <- r1 * N1 * (K1 - N1 - a21 * N2) / K1
    dN2 <- ___
    N1 <- N1 + dt * dN1
    N2 <- N2 + dt * dN2
    d$N1[i + 1] <- N1
    d$N2[i + 1] <- N2
  }
  d
}

d <- rbind(
  cbind(competencia(0.5, 0.5, 30, 20), r = "r1 = 0.5, r2 = 0.5"),
  cbind(competencia(2, 0.1, 30, 20),   r = "r1 = 2, r2 = 0.1"),
  cbind(competencia(0.1, 2, 30, 20),   r = "r1 = 0.1, r2 = 2"))

ggplot(d, aes(N1, N2, colour = r)) +
  annotate("segment", x = 0, y = 200, xend = 100, yend = 0,
           colour = "#257de0", linewidth = 0.4) +
  annotate("segment", x = 0, y = 100, xend = 200, yend = 0,
           colour = "#f47230", linewidth = 0.4, linetype = "42") +
  geom_path(linewidth = 1) +
  scale_colour_manual(values = c("#222222", "#00b894", "#8e44ad")) +
  coord_cartesian(xlim = c(0, 110), ylim = c(0, 110)) +
  labs(x = expression(N[1]), y = expression(N[2]), colour = NULL) +
  guides(colour = guide_legend(ncol = 1))

# Pregunta 6. ¿Afectan las tasas de crecimiento el resultado de la competencia? ¿Por
# qué?

# Pregunta 7. Repita lo mismo con los parámetros del segundo caso, comenzando con 30
# individuos de la especie 1 y 20 de la especie 2. ¿Es cierto que las tasas de
# crecimiento nunca importan?

tail(competencia(0.5, 0.5, 30, 20, K2 = 250, a12 = 3), 1)
tail(competencia(0.25, 1, 30, 20, K2 = 250, a12 = 3), 1)

