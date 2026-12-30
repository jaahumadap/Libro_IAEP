# Práctica 1: demografía de Homo sapiens
# Introducción a la Ecología de Poblaciones, Jorge A. Ahumada
#
# Ejecute el código línea por línea. Donde vea ___ hay que escribir el código que falta.
# Las respuestas están en la página de la práctica.


# La salida de campo ----------------------------------------------------

sample(1:10, 30, replace = TRUE)


# Los datos -------------------------------------------------------------

library(ggplot2)

# edad al comienzo de cada clase
edad <- seq(0, 100, by = 10)
# número de muertos en cada clase
hombres <- c(16, 21, 25, 9, 27, 28, 49, 52, 31, 4, 3)
mujeres <- c(25, 8, 12, 17, 13, 25, 35, 38, 40, 15, 1)
sum(hombres)
sum(mujeres)


# Paso 1: ¿cuántos llegan vivos a cada edad? ----------------------------

vivos <- function(d) {
  # muertos antes de cada edad
  antes <- cumsum(c(0, d[-length(d)]))
  # individuos vivos a cada edad
  ___
}
a_h <- vivos(hombres)
a_m <- vivos(mujeres)
data.frame(edad, a_h, a_m)


# Paso 2: las curvas de sobrevivencia -----------------------------------

l_h <- a_h / a_h[1]
l_m <- a_m / a_m[1]

datos <- data.frame(edad = c(edad, edad),
                    l = c(l_h, l_m),
                    sexo = rep(c("Hombres", "Mujeres"), each = 11))

ggplot(datos, aes(edad, l, colour = sexo, linetype = sexo)) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 1.8) +
  scale_y_log10() +
  scale_colour_manual(values = c("#257de0", "#f47230")) +
  labs(x = "Edad (años)", colour = NULL, linetype = NULL,
       y = expression(l[x] ~ "(escala log)"))

# Pregunta 1. ¿Qué tipo de curva es? ¿Existen diferencias entre hombres y mujeres?


# Paso 3: la mortalidad de cada edad ------------------------------------

q_h <- ___
q_m <- ___
round(data.frame(edad, q_h, q_m), 2)

datos$q <- c(q_h, q_m)

ggplot(datos, aes(edad, q, colour = sexo, linetype = sexo)) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 1.8) +
  scale_colour_manual(values = c("#257de0", "#f47230")) +
  labs(x = "Edad (años)", y = expression(q[x]),
       colour = NULL, linetype = NULL)

# Pregunta 2. ¿A qué edades es más diferente la mortalidad de los dos sexos? ¿Por qué no
# hay que confiar mucho en los valores de las dos últimas clases?


# Paso 4: la esperanza de vida ------------------------------------------

esperanza <- function(l) {
  # suma de l desde cada edad hasta la última
  suma <- rev(cumsum(rev(l)))
  10 * suma / l - 5
}
round(data.frame(edad, e_h = esperanza(l_h), e_m = esperanza(l_m)), 1)

# Pregunta 3. ¿Cuál era la esperanza de vida al nacer de cada sexo? Una mujer que llega
# a los 50 años, ¿a qué edad se espera que muera? ¿Por qué es diferente de la esperanza
# de vida al nacer?


# Paso 5: sus propios datos ---------------------------------------------

tumbas <- read.csv("cementerio.csv")
tumbas$edad <- tumbas$muerte - tumbas$nacimiento
tumbas$clase <- cut(tumbas$edad, c(seq(0, 100, by = 10), Inf),
                    right = FALSE)
tabla <- table(tumbas$clase, tumbas$sexo)
tabla
hombres <- as.vector(tabla[, "hombre"])
mujeres <- as.vector(tabla[, "mujer"])

# Pregunta 4. ¿Se parecen sus curvas a las del curso anterior? Compare también los que
# murieron antes de 1950 con los que murieron después.

# Pregunta 5. Una tabla de vida como ésta supone que las tumbas son una muestra
# representativa de una población estable. ¿Qué supuestos se están violando? ¿Cómo
# afectaría cada uno la esperanza de vida que calculamos?

