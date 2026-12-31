# Siluetas de animales para las gráficas del libro. Cada archivo .csv de esta carpeta tiene el
# contorno de un animal. Provienen de PhyloPic (phylopic.org); ver creditos.csv.
#
# nombre: nombre del archivo, sin .csv
# x, y:   posición del centro dentro de la gráfica, de 0 a 1 (menos de 0 queda fuera de los ejes)
# alto:   altura en centímetros
# log:    TRUE si los dos ejes de la gráfica están en escala logarítmica
icono <- function(nombre, x, y, alto = 1, color = "#333333", log = FALSE) {
  inicio <- if (log) 0 else -Inf
  d <- read.csv(file.path("iconos", paste0(nombre, ".csv")))
  ggplot2::annotation_custom(grid::pathGrob(
    x = grid::unit(x, "npc") + grid::unit(alto * (d$x - max(d$x) / 2), "cm"),
    y = grid::unit(y, "npc") + grid::unit(alto * (d$y - 0.5), "cm"),
    id = d$parte, rule = "evenodd", gp = grid::gpar(fill = color, col = NA)),
    xmin = inicio, ymin = inicio)
}
