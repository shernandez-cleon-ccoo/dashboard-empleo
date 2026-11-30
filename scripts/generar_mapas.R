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
preparar <- function(g, ids, tolerancia) {
  g <- sf::st_transform(g, 3857) |> sf::st_simplify(preserveTopology = TRUE, dTolerance = tolerancia) |>
    sf::st_transform(4326)
  pts <- sf::st_coordinates(sf::st_point_on_surface(sf::st_geometry(g)))
  list(poligonos = a_tabla(g, ids),
       etiquetas = data.frame(id = ids, x = pts[, 1], y = pts[, 2]))
}

ccaa <- esp_get_ccaa(moveCAN = TRUE, epsg = 4326)
prov <- esp_get_prov(moveCAN = TRUE, epsg = 4326)
caja <- sf::st_coordinates(esp_get_can_box(moveCAN = TRUE, epsg = 4326))[, 1:2]

geo <- list(
  ccaa = preparar(ccaa, paste0("CA", ccaa$codauto), 1500),
  prov = preparar(prov, sprintf("PR%02d", as.integer(prov$cpro)), 1000),
  caja_canarias = data.frame(x = caja[, 1], y = caja[, 2])
)
saveRDS(geo, "data/geo.rds")
cat("geo.rds:", round(file.size("data/geo.rds") / 1024), "KB ·",
    length(unique(geo$ccaa$poligonos$id)), "CCAA ·", length(unique(geo$prov$poligonos$id)), "provincias\n")
