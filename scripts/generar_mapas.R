# Genera data/geo.rds con los contornos de CCAA y provincias (mapSpain),
# simplificados y en tablas de coordenadas, para que la app pinte los
# mapas con plotly sin necesitar sf ni descargar nada al arrancar.
suppressPackageStartupMessages({ library(sf); library(mapSpain); library(dplyr) })
sf::sf_use_s2(FALSE)

a_tabla <- function(g, ids) {
  g <- sf::st_cast(sf::st_geometry(g), "MULTIPOLYGON")
  dplyr::bind_rows(lapply(seq_along(g), function(i) {
    partes <- unlist(g[[i]], recursive = FALSE)          # anillos
    dplyr::bind_rows(lapply(partes, function(m) rbind(as.data.frame(m), c(NA, NA)))) |>
      setNames(c("x", "y")) |> dplyr::mutate(id = ids[i])
  }))
}
# Centro visual de un territorio (punto interior más alejado del borde, «polo de
# inaccesibilidad»), en el polígono principal (el de mayor área). ry escala la y
# como se dibuja el mapa (scaleratio), para que el centro sea el que se ve.
centro_visual <- function(x, y, ry = 1.25, n = 60) {
  y <- y * ry
  corte <- cumsum(is.na(x)); ok <- !is.na(x)
  anillos <- split(data.frame(x = x[ok], y = y[ok]), corte[ok])
  area <- function(a) abs(sum(a$x * c(a$y[-1], a$y[1]) - c(a$x[-1], a$x[1]) * a$y)) / 2
  a <- anillos[[which.max(vapply(anillos, area, 0))]]
  dentro <- function(px, py) {
    n <- nrow(a); j <- c(n, seq_len(n - 1)); res <- logical(length(px))
    for (i in seq_len(n)) {
      xi <- a$x[i]; yi <- a$y[i]; xj <- a$x[j[i]]; yj <- a$y[j[i]]
      cruza <- ((yi > py) != (yj > py)) & (px < (xj - xi) * (py - yi) / (yj - yi + 1e-12) + xi)
      res <- xor(res, cruza)
    }
    res
  }
  dist_borde <- function(px, py) {
    x1 <- a$x; y1 <- a$y; x2 <- c(a$x[-1], a$x[1]); y2 <- c(a$y[-1], a$y[1])
    vapply(seq_along(px), function(k) {
      dx <- x2 - x1; dy <- y2 - y1
      t <- pmin(pmax(((px[k] - x1) * dx + (py[k] - y1) * dy) / (dx^2 + dy^2 + 1e-12), 0), 1)
      min(sqrt((x1 + t * dx - px[k])^2 + (y1 + t * dy - py[k])^2))
    }, 0)
  }
  rx <- range(a$x); rg <- range(a$y); mejor <- c(mean(rx), mean(rg)); mejor_d <- -Inf
  for (iter in 1:3) {                              # rejilla y refinado alrededor del mejor punto
    g <- expand.grid(x = seq(rx[1], rx[2], length.out = n), y = seq(rg[1], rg[2], length.out = n))
    g <- g[dentro(g$x, g$y), ]
    if (!nrow(g)) break
    d <- dist_borde(g$x, g$y); k <- which.max(d)
    if (d[k] > mejor_d) { mejor <- c(g$x[k], g$y[k]); mejor_d <- d[k] }
    ax <- diff(rx) / n * 3; ay <- diff(rg) / n * 3
    rx <- mejor[1] + c(-ax, ax); rg <- mejor[2] + c(-ay, ay)
  }
  c(x = mejor[1], y = mejor[2] / ry)
}

# Rejilla de puntos dentro de cada territorio (par-impar sobre todos sus anillos),
# para que la etiqueta emergente salga en cualquier punto del área.
rejilla_territorios <- function(pol, paso) {
  do.call(rbind, lapply(unique(pol$id), function(i) {
    d <- pol[pol$id == i, ]
    corte <- cumsum(is.na(d$x)); ok <- !is.na(d$x)
    anillos <- split(data.frame(x = d$x[ok], y = d$y[ok]), corte[ok])
    g <- expand.grid(x = seq(floor(min(d$x, na.rm = TRUE) / paso) * paso, max(d$x, na.rm = TRUE), by = paso),
                     y = seq(floor(min(d$y, na.rm = TRUE) / paso) * paso, max(d$y, na.rm = TRUE), by = paso))
    dentro <- logical(nrow(g))
    for (a in anillos) {
      n <- nrow(a); j <- c(n, seq_len(n - 1))
      for (k in seq_len(n)) {
        xi <- a$x[k]; yi <- a$y[k]; xj <- a$x[j[k]]; yj <- a$y[j[k]]
        dentro <- xor(dentro, ((yi > g$y) != (yj > g$y)) & (g$x < (xj - xi) * (g$y - yi) / (yj - yi + 1e-12) + xi))
      }
    }
    g <- g[dentro, , drop = FALSE]
    # Territorios muy pequeños (Ceuta, Melilla): al menos su centro
    if (!nrow(g)) g <- data.frame(x = mean(d$x, na.rm = TRUE), y = mean(d$y, na.rm = TRUE))
    data.frame(id = i, x = g$x, y = g$y)
  }))
}

preparar <- function(g, ids, tolerancia, paso_rejilla) {
  g <- sf::st_transform(g, 3857) |> sf::st_simplify(preserveTopology = TRUE, dTolerance = tolerancia) |>
    sf::st_transform(4326)
  pol <- a_tabla(g, ids)
  pts <- t(sapply(ids, function(i) { d <- pol[pol$id == i, ]; centro_visual(d$x, d$y) }))
  list(poligonos = pol,
       etiquetas = data.frame(id = ids, x = pts[, 1], y = pts[, 2]),
       rejilla = rejilla_territorios(pol, paso_rejilla))
}

ccaa <- esp_get_ccaa(moveCAN = TRUE, epsg = 4326)
prov <- esp_get_prov(moveCAN = TRUE, epsg = 4326)
caja <- sf::st_coordinates(esp_get_can_box(moveCAN = TRUE, epsg = 4326))[, 1:2]

geo <- list(
  ccaa = preparar(ccaa, paste0("CA", ccaa$codauto), 1500, 0.1),
  prov = preparar(prov, sprintf("PR%02d", as.integer(prov$cpro)), 1000, 0.07),
  caja_canarias = data.frame(x = caja[, 1], y = caja[, 2])
)
saveRDS(geo, "data/geo.rds")
cat("geo.rds:", round(file.size("data/geo.rds") / 1024), "KB ·",
    length(unique(geo$ccaa$poligonos$id)), "CCAA ·", length(unique(geo$prov$poligonos$id)), "provincias\n")
