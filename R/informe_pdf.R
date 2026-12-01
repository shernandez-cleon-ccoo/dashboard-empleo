# ══════════════════════════════════════════════════════════════════════
#  INFORME PDF DEL DASHBOARD
#  Se dibuja con ggplot2 y grid sobre un dispositivo PDF de R: no necesita
#  LaTeX, pandoc ni un navegador, así que funciona igual en Connect Cloud.
#
#  generar_informe(archivo, ctx), donde ctx es una lista con:
#    panel, secciones, geo, logo, terr, comp, per, per_ext, desde, lectura
# ══════════════════════════════════════════════════════════════════════

suppressPackageStartupMessages(library(ggplot2))

# ── Estilo común ────────────────────────────────────────────────────
inf_num  <- scales::label_number(big.mark = ".", decimal.mark = ",")
inf_num1 <- scales::label_number(big.mark = ".", decimal.mark = ",", accuracy = 0.1)
inf_tema <- function() {
  theme_minimal(base_size = 8.5, base_family = "sans") +
    theme(plot.title = element_text(size = 9.5, face = "bold", colour = "#333333"),
          plot.subtitle = element_text(size = 7.5, colour = "#666666"),
          legend.position = "bottom", legend.title = element_blank(),
          legend.key.height = unit(3, "mm"), legend.margin = margin(0, 0, 0, 0),
          panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
          axis.title = element_blank(), plot.margin = margin(4, 8, 4, 4))
}
inf_eje_meses <- function(fechas, n = 7) {
  f <- sort(unique(fechas)); paso <- max(1, ceiling(length(f) / n))
  sel <- f[seq(length(f), 1, by = -paso)]
  scale_x_date(breaks = sel, labels = etiqueta_mes(sel), expand = expansion(mult = 0.02))
}
inf_vacio <- function(titulo, msg = "Sin datos para esta selección") {
  ggplot() + annotate("text", x = 0, y = 0, label = msg, colour = "#888888", size = 3) +
    labs(title = titulo) + theme_void(base_size = 8.5) +
    theme(plot.title = element_text(size = 9.5, face = "bold", colour = "#333333"))
}

# ── Acceso a datos ──────────────────────────────────────────────────
inf_serie <- function(ctx, id, ind, col = "valor", hasta = ctx$per) {
  ctx$panel |>
    dplyr::filter(.data$id == !!id, indicador == ind, periodo >= ctx$desde, periodo <= hasta) |>
    dplyr::transmute(periodo, y = .data[[col]]) |>
    dplyr::filter(!is.na(y))
}
inf_dato <- function(ctx, id, ind, p) {
  r <- ctx$panel |> dplyr::filter(.data$id == !!id, indicador == ind, periodo <= p) |>
    dplyr::filter(periodo == max(periodo))
  if (nrow(r)) r[1, ] else NULL
}
hay_cmp <- function(ctx) !is.null(ctx$comp) && ctx$comp != ctx$terr

# ── Gráficos ────────────────────────────────────────────────────────
# Volumen: territorio en el eje izquierdo y comparación (puntos) en el derecho
g_nivel <- function(ctx, ind, titulo, color, hasta = ctx$per) {
  d <- inf_serie(ctx, ctx$terr, ind, hasta = hasta)
  if (!nrow(d)) return(inf_vacio(titulo))
  g <- ggplot(d, aes(periodo, y)) + geom_line(colour = color, linewidth = 0.8)
  sub <- nombre_terr(ctx$terr)
  if (hay_cmp(ctx)) {
    dc <- inf_serie(ctx, ctx$comp, ind, hasta = hasta)
    if (nrow(dc) > 1 && diff(range(dc$y)) > 0 && diff(range(d$y)) > 0) {
      b <- diff(range(d$y)) / diff(range(dc$y)); a <- min(d$y) - b * min(dc$y)
      g <- g + geom_line(data = dc, aes(y = a + b * y), colour = col_comp, linetype = "22", linewidth = 0.6) +
        scale_y_continuous(labels = inf_num, sec.axis = sec_axis(~ (. - a) / b, labels = inf_num))
      sub <- paste0(sub, " (línea, eje izquierdo) · ", nombre_terr(ctx$comp), " (puntos, eje derecho)")
    }
  }
  if (is.null(g$scales$get_scales("y"))) g <- g + scale_y_continuous(labels = inf_num)
  g + inf_eje_meses(d$periodo) + labs(title = titulo, subtitle = sub) + inf_tema()
}

# Barras de variación del territorio + línea de puntos de la comparación
g_var <- function(ctx, ind, titulo, tipo = "a", sentido = 1, hasta = ctx$per, ratio = FALSE) {
  col <- paste0("var_", tipo, if (ratio) "_abs" else "_pct")
  d <- inf_serie(ctx, ctx$terr, ind, col, hasta)
  if (!nrow(d)) return(inf_vacio(titulo))
  d$fav <- ifelse(sentido == 0, "n", ifelse(d$y * sentido >= 0, "f", "d"))
  g <- ggplot(d, aes(periodo, y)) +
    geom_col(aes(fill = fav), width = 25, show.legend = FALSE) +
    scale_fill_manual(values = c(f = col_bueno, d = col_malo, n = "#6BAED6")) +
    geom_hline(yintercept = 0, colour = "#999999", linewidth = 0.3)
  sub <- paste0("Barras: ", nombre_terr(ctx$terr))
  if (hay_cmp(ctx)) {
    dc <- inf_serie(ctx, ctx$comp, ind, col, hasta)
    g <- g + geom_line(data = dc, colour = col_comp, linetype = "22", linewidth = 0.6)
    sub <- paste0(sub, " · Puntos: ", nombre_terr(ctx$comp))
  }
  g + scale_y_continuous(labels = inf_num1) + inf_eje_meses(d$periodo) +
    labs(title = titulo, subtitle = paste0(sub, if (ratio) " · en puntos" else " · en %")) + inf_tema()
}

# Porcentaje de reparto: territorio y comparación en la misma escala
g_peso <- function(ctx, ind, titulo, color = col_afil, hasta = ctx$per) {
  d <- inf_serie(ctx, ctx$terr, ind, hasta = hasta) |> dplyr::mutate(t = nombre_terr(ctx$terr))
  if (!nrow(d)) return(inf_vacio(titulo))
  if (hay_cmp(ctx)) d <- dplyr::bind_rows(d, inf_serie(ctx, ctx$comp, ind, hasta = hasta) |>
                                            dplyr::mutate(t = nombre_terr(ctx$comp)))
  d$t <- factor(d$t, levels = unique(d$t))
  ggplot(d, aes(periodo, y, colour = t, linetype = t)) + geom_line(linewidth = 0.7) +
    scale_colour_manual(values = c(color, col_comp)) + scale_linetype_manual(values = c("solid", "22")) +
    scale_y_continuous(labels = inf_num1) + inf_eje_meses(d$periodo) +
    labs(title = titulo, subtitle = "En %") + inf_tema()
}

# Variación interanual por grupos en el mes, territorio frente a comparación
g_grupos <- function(ctx, grupos, titulo, p = ctx$per) {
  ids <- unique(c(ctx$terr, if (hay_cmp(ctx)) ctx$comp))
  d <- ctx$panel |> dplyr::filter(id %in% ids, indicador %in% names(grupos), periodo == p, !is.na(var_a_pct)) |>
    dplyr::mutate(grupo = factor(grupos[indicador], levels = grupos),
                  t = factor(nombre_terr(id), levels = nombre_terr(ids)))
  if (!nrow(d)) return(inf_vacio(titulo))
  ggplot(d, aes(grupo, var_a_pct, fill = t)) +
    geom_col(position = position_dodge(width = 0.8), width = 0.75) +
    geom_text(aes(label = fmt_signo(var_a_pct, 1, " %"), vjust = ifelse(var_a_pct >= 0, -0.4, 1.3)),
              position = position_dodge(width = 0.8), size = 2.3) +
    geom_hline(yintercept = 0, colour = "#999999", linewidth = 0.3) +
    scale_fill_manual(values = c(col_afil, "#BDBDBD")) +
    scale_y_continuous(labels = inf_num1, expand = expansion(mult = 0.18)) +
    labs(title = titulo, subtitle = paste("Variación interanual (%) ·", etiqueta_mes(p))) + inf_tema()
}

# Sectores: variación interanual o, si cruza el cambio de CNAE, desde enero de 2026
g_sectores_var <- function(ctx) {
  sect <- c(Agricultura = "agricultura", Industria = "industria", Construcción = "construccion", Servicios = "servicios")
  base <- ctx$per %m-% months(12)
  if (cnae_de(base) != cnae_de(ctx$per)) base <- max(base, cambio_cnae)
  titulo <- "Afiliación y paro por sector"
  if (base == ctx$per) return(inf_vacio(titulo, "Primer mes con la CNAE-2025: no se compara con la CNAE-2009"))
  v <- function(ind) {
    a <- inf_dato(ctx, ctx$terr, ind, ctx$per); b <- ctx$panel |> dplyr::filter(id == ctx$terr, indicador == ind, periodo == base)
    if (is.null(a) || a$periodo != ctx$per || !nrow(b)) NA_real_ else 100 * (a$valor / b$valor[1] - 1)
  }
  d <- dplyr::bind_rows(
    tibble::tibble(sector = names(sect), serie = "Afiliación", v = vapply(paste0("afil_sector_", sect), v, 0)),
    tibble::tibble(sector = names(sect), serie = "Paro registrado", v = vapply(paste0("paro_", sect), v, 0))) |>
    dplyr::mutate(sector = factor(sector, levels = names(sect))) |> dplyr::filter(!is.na(v))
  if (!nrow(d)) return(inf_vacio(titulo))
  sub <- if (base == ctx$per %m-% months(12)) paste("Variación interanual (%) ·", etiqueta_mes(ctx$per)) else
    paste0("Variación desde ", mes_largo(base), " (%) · CNAE-2025: no se compara con 2025 (CNAE-2009)")
  ggplot(d, aes(sector, v, fill = serie)) +
    geom_col(position = position_dodge(width = 0.8), width = 0.75) +
    geom_text(aes(label = fmt_signo(v, 1, " %"), vjust = ifelse(v >= 0, -0.4, 1.3)),
              position = position_dodge(width = 0.8), size = 2.3) +
    geom_hline(yintercept = 0, colour = "#999999", linewidth = 0.3) +
    scale_fill_manual(values = c(col_afil, col_paro)) +
    scale_y_continuous(labels = inf_num1, expand = expansion(mult = 0.2)) +
    labs(title = titulo, subtitle = sub) + inf_tema()
}

g_cuota_paro <- function(ctx) {
  sect <- c(paro_agricultura = "Agricultura", paro_industria = "Industria", paro_construccion = "Construcción",
            paro_servicios = "Servicios", paro_sin_empleo = "Sin empleo anterior")
  ids <- unique(c(ctx$terr, if (hay_cmp(ctx)) ctx$comp))
  d <- ctx$panel |> dplyr::filter(id %in% ids, periodo == ctx$per, indicador %in% c(names(sect), "paro"))
  if (!nrow(d)) return(inf_vacio("Reparto del paro por sector"))
  tot <- d |> dplyr::filter(indicador == "paro") |> dplyr::select(id, total = valor)
  d <- d |> dplyr::filter(indicador != "paro") |> dplyr::left_join(tot, by = "id") |>
    dplyr::mutate(cuota = 100 * valor / total, sector = factor(sect[indicador], levels = rev(sect)),
                  t = factor(nombre_terr(id), levels = nombre_terr(ids)))
  ggplot(d, aes(cuota, sector, fill = t)) +
    geom_col(position = position_dodge(width = 0.8), width = 0.75) +
    geom_text(aes(label = paste0(fmt_num(cuota, 1), " %")), position = position_dodge(width = 0.8),
              hjust = -0.15, size = 2.3) +
    scale_fill_manual(values = c(col_paro, "#BDBDBD")) +
    scale_x_continuous(labels = inf_num1, expand = expansion(mult = c(0, 0.18))) +
    labs(title = "Reparto del paro por sector", subtitle = paste("% del total ·", etiqueta_mes(ctx$per))) +
    inf_tema() + theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line())
}

g_contratos <- function(ctx) {
  d <- dplyr::bind_rows(inf_serie(ctx, ctx$terr, "contratos_indefinidos") |> dplyr::mutate(tipo = "Indefinidos"),
                        inf_serie(ctx, ctx$terr, "contratos_temporales") |> dplyr::mutate(tipo = "Temporales"))
  if (!nrow(d)) return(inf_vacio("Contratos registrados"))
  ggplot(d, aes(periodo, y, fill = tipo)) + geom_col(width = 25) +
    scale_fill_manual(values = c(Indefinidos = "#2CA25F", Temporales = "#FD8D3C")) +
    scale_y_continuous(labels = inf_num) + inf_eje_meses(d$periodo) +
    labs(title = "Contratos registrados", subtitle = nombre_terr(ctx$terr)) + inf_tema()
}

g_prest_estructura <- function(ctx) {
  tipos <- c(prest_contributiva = "Contributiva", prest_subsidio = "Subsidio", prest_rai = "RAI", prest_agraria = "Subsidio agrario")
  d <- ctx$panel |> dplyr::filter(id == ctx$terr, indicador %in% c(names(tipos), "prestaciones"),
                                  periodo >= ctx$desde, periodo <= ctx$per)
  if (!nrow(d)) return(inf_vacio("Reparto por tipo de prestación"))
  tot <- d |> dplyr::filter(indicador == "prestaciones") |> dplyr::select(periodo, total = valor)
  d <- d |> dplyr::filter(indicador != "prestaciones") |> dplyr::left_join(tot, by = "periodo") |>
    dplyr::mutate(y = 100 * valor / total, tipo = factor(tipos[indicador], levels = rev(tipos))) |>
    dplyr::filter(!is.na(y))
  ggplot(d, aes(periodo, y, fill = tipo)) + geom_col(width = 25) +
    scale_fill_manual(values = c(Contributiva = "#1F5A96", Subsidio = "#6BAED6", RAI = "#F39C12", `Subsidio agrario` = "#90C057"),
                      breaks = unname(tipos)) +
    scale_y_continuous(labels = inf_num1, limits = c(0, 100.5)) + inf_eje_meses(d$periodo) +
    labs(title = "Reparto por tipo de prestación", subtitle = paste(nombre_terr(ctx$terr), "· % del total")) + inf_tema()
}

# Mapa de la variación interanual por comunidad o por provincia, según el tipo
# de análisis (con el territorio elegido remarcado)
g_mapa <- function(ctx, ind, titulo, sentido = 1, p = ctx$per) {
  if (is.null(ctx$geo)) return(inf_vacio(titulo, "Faltan los contornos de los mapas"))
  nivel <- ctx$nivel_mapa %||% "prov"
  pol <- ctx$geo[[nivel]]$poligonos
  pol$grupo <- paste(pol$id, cumsum(is.na(pol$x)))
  pol <- pol[!is.na(pol$x), ]
  v <- ctx$panel |> dplyr::filter(indicador == ind, periodo == p, startsWith(id, if (nivel == "prov") "PR" else "CA")) |> dplyr::select(id, v = var_a_pct)
  if (!nrow(v) || all(is.na(v$v))) return(inf_vacio(titulo))
  pol <- dplyr::left_join(pol, v, by = "id")
  esc <- escala_mapa(v$v, TRUE, sentido)
  marcar <- if (ctx$terr == "ES") character() else if (nivel == "ccaa" && startsWith(ctx$terr, "PR"))
    territorios$padre[territorios$id == ctx$terr] else ctx$terr
  ggplot(pol, aes(x, y, group = grupo)) +
    geom_polygon(aes(fill = v), colour = "white", linewidth = 0.15) +
    geom_polygon(data = pol[pol$id %in% marcar, ], fill = NA, colour = "#212121", linewidth = 0.45) +
    geom_path(data = transform(ctx$geo$caja_canarias, grupo = "caja"), colour = "#999999", linewidth = 0.3) +
    scale_fill_gradientn(colours = esc$cols, values = esc$pos, limits = esc$dominio,
                         breaks = if (length(esc$marcas) > 5) esc$marcas[seq(1, length(esc$marcas), by = 2)] else esc$marcas,
                         labels = function(x) paste0(fmt_num(x, if (all(x == round(x), na.rm = TRUE)) 0 else 1), " %"),
                         na.value = "#E0E0E0") +
    coord_quickmap() +
    labs(title = titulo, subtitle = paste("Variación interanual por", if (nivel == "prov") "provincia" else "comunidad autónoma",
                                          "·", etiqueta_mes(p))) +
    theme_void(base_size = 8.5, base_family = "sans") +
    theme(plot.title = element_text(size = 9.5, face = "bold", colour = "#333333"),
          plot.subtitle = element_text(size = 7.5, colour = "#666666"),
          legend.position = "bottom", legend.title = element_blank(),
          legend.key.width = unit(12, "mm"), legend.key.height = unit(2.5, "mm"))
}

# ── Maquetación de páginas ──────────────────────────────────────────
inf_cabecera <- function(ctx, titulo, pagina) {
  grid::grid.rect(x = 0, y = 1, width = 1, height = grid::unit(16, "mm"), just = c("left", "top"),
                  gp = grid::gpar(fill = "#DD4B39", col = NA))
  grid::grid.text(titulo, x = grid::unit(12, "mm"), y = grid::unit(1, "npc") - grid::unit(8, "mm"), just = "left",
                  gp = grid::gpar(col = "white", fontsize = 15, fontface = "bold"))
  grid::grid.text(paste(nombre_terr(ctx$terr), "·", mes_largo(ctx$per)), x = grid::unit(1, "npc") - grid::unit(12, "mm"),
                  y = grid::unit(1, "npc") - grid::unit(8, "mm"), just = "right",
                  gp = grid::gpar(col = "white", fontsize = 9.5))
  grid::grid.text(paste0("CCOO Castilla y León · Fuentes: TGSS y SEPE · Página ", pagina),
                  x = 0.5, y = grid::unit(6, "mm"), gp = grid::gpar(col = "#888888", fontsize = 7))
}

# Coloca una lista de ggplots en una rejilla bajo la cabecera
inf_rejilla <- function(graficos, filas, ncol = 2, alturas = NULL, arriba = 20, abajo = 12) {
  alturas <- alturas %||% rep(1, filas)
  vp <- grid::viewport(x = 0.5, y = grid::unit(abajo, "mm"), just = "bottom",
                       width = grid::unit(1, "npc") - grid::unit(16, "mm"),
                       height = grid::unit(1, "npc") - grid::unit(arriba + abajo, "mm"),
                       layout = grid::grid.layout(filas, ncol, heights = grid::unit(alturas, "null")))
  grid::pushViewport(vp)
  for (k in seq_along(graficos)) {
    g <- graficos[[k]]; if (is.null(g)) next
    pos <- g$pos %||% list(fila = (k - 1) %/% ncol + 1, col = (k - 1) %% ncol + 1)
    print(g$g, vp = grid::viewport(layout.pos.row = pos$fila, layout.pos.col = pos$col))
  }
  grid::popViewport()
}
celda <- function(g, fila, col) list(g = g, pos = list(fila = fila, col = col))

inf_texto <- function(lineas, x, y, ancho_car = 105, tam = 9.5, interlinea = 1.45, color = "#333333") {
  for (parrafo in lineas) {
    for (l in strwrap(parrafo, width = ancho_car)) {
      grid::grid.text(l, x = x, y = y, just = c("left", "top"), gp = grid::gpar(fontsize = tam, col = color))
      y <- y - grid::unit(tam * interlinea, "points")
    }
    y <- y - grid::unit(tam * 0.6, "points")
  }
  y
}

# Tabla «Panorama laboral»: dato, variación mensual y anual en personas y en %
inf_tabla <- function(ctx, y) {
  pe <- ctx$per_ext
  filas <- list(
    list("POBLACIÓN AFILIADA", "afiliacion", 0, TRUE), list("Hombres", "afil_hombres", 1), list("Mujeres", "afil_mujeres", 1),
    list("Régimen General (incl. S.E. Agrario y Hogar)", "afil_general", 1), list("Régimen Autónomos", "afil_autonomos", 1),
    list("Régimen General (sin S.E. Agrario y Hogar)", "afil_rg_sin_se", 1),
    list("Indefinidos permanentes", "afil_ctr_indef_perm", 2), list("Indefinidos fijos discontinuos", "afil_ctr_fijo_disc", 2),
    list("Otros", "afil_ctr_otros", 2), list("Temporales", "afil_ctr_temporal", 2),
    list("Afiliación extranjera", "afil_extranjera", 1, FALSE, pe),
    list("PARO REGISTRADO", "paro", 0, TRUE), list("Hombres", "paro_hombres", 1), list("Mujeres", "paro_mujeres", 1),
    list("Menores de 25 años", "paro_menores25", 1), list("25 años y más", "paro_25ymas", 1),
    list("Españoles/as", "paro_espanoles", 1), list("Extranjeros/as", "paro_extranjeros", 1),
    list("CONTRATOS REGISTRADOS", "contratos", 0, TRUE), list("Indefinidos", "contratos_indefinidos", 1),
    list("Temporales", "contratos_temporales", 1))
  # bordes derechos de las columnas numéricas
  xs <- grid::unit(c(12, 118, 141, 158, 182, 199), "mm")
  fila_h <- 5.4
  cab1 <- function(txt, x0, x1) grid::grid.text(txt, x = (x0 + x1) / 2, y = y - grid::unit(2.8, "mm"),
                                                 gp = grid::gpar(fontsize = 7.5, fontface = "bold", col = "#444444"))
  grid::grid.rect(x = grid::unit(10, "mm"), y = y, width = grid::unit(190, "mm"), height = grid::unit(11, "mm"),
                  just = c("left", "top"), gp = grid::gpar(fill = "#F2F2F2", col = NA))
  cab1("Variación mensual", grid::unit(124, "mm"), grid::unit(158, "mm"))
  cab1("Variación anual", grid::unit(164, "mm"), grid::unit(199, "mm"))
  sub <- c("", "Personas", "Personas", "%", "Personas", "%")
  for (k in 2:6) grid::grid.text(sub[k], x = xs[k], y = y - grid::unit(8, "mm"), just = "right",
                                 gp = grid::gpar(fontsize = 7, col = "#666666"))
  grid::grid.text("Dato", x = xs[2], y = y - grid::unit(2.8, "mm"), just = "right",
                  gp = grid::gpar(fontsize = 7.5, fontface = "bold", col = "#444444"))
  y <- y - grid::unit(11, "mm")
  for (f in filas) {
    p <- if (length(f) >= 5) f[[5]] else ctx$per
    r <- inf_dato(ctx, ctx$terr, f[[2]], p)
    if (is.null(r)) next
    negrita <- length(f) >= 4 && isTRUE(f[[4]])
    if (negrita) grid::grid.rect(x = grid::unit(10, "mm"), y = y, width = grid::unit(190, "mm"), height = grid::unit(fila_h, "mm"),
                                 just = c("left", "top"), gp = grid::gpar(fill = "#FBE9E7", col = NA))
    etiqueta <- paste0(strrep("   ", f[[3]]), f[[1]], if (r$periodo < ctx$per) paste0(" · ", etiqueta_mes(r$periodo)))
    txt <- c(etiqueta, fmt_num(r$valor), fmt_signo(r$var_m_abs, 0), fmt_num(r$var_m_pct, 1),
             fmt_signo(r$var_a_abs, 0), fmt_num(r$var_a_pct, 1))
    txt[is.na(txt) | txt == "NA"] <- "–"
    for (k in seq_along(txt)) grid::grid.text(txt[k], x = xs[k], y = y - grid::unit(fila_h / 2, "mm"),
                                             just = if (k == 1) "left" else "right",
                                             gp = grid::gpar(fontsize = 7.5, col = "#333333", fontface = if (negrita) "bold" else "plain"))
    grid::grid.lines(x = grid::unit(c(10, 200), "mm"), y = y - grid::unit(fila_h, "mm"), gp = grid::gpar(col = "#EEEEEE", lwd = 0.5))
    y <- y - grid::unit(fila_h, "mm")
  }
  y
}

# Ranking de variación (mensual o anual) de los territorios del ámbito, con la
# comunidad y España como referencia (como en la nota de coyuntura)
g_ranking <- function(ctx, ind, tipo, titulo, sentido) {
  col <- paste0("var_", tipo, "_pct")
  ccaa <- if (startsWith(ctx$terr, "PR")) territorios$padre[territorios$id == ctx$terr] else ctx$terr
  ids <- if (ctx$terr == "ES") territorios$id[territorios$nivel == "Comunidad autónoma"]
         else c(territorios$id[territorios$padre %in% ccaa & territorios$nivel == "Provincia"], ccaa)
  d <- ctx$panel |> dplyr::filter(id %in% c(ids, "ES"), indicador == ind, periodo == ctx$per) |>
    dplyr::transmute(id, v = .data[[col]]) |> dplyr::filter(!is.na(v))
  if (!nrow(d)) return(inf_vacio(titulo))
  d <- d |> dplyr::mutate(nombre = ifelse(id %in% c("ES", ccaa) & ctx$terr != "ES" | id == "ES",
                                          toupper(nombre_terr(id)), nombre_terr(id)),
                          tipo_b = ifelse(id == ctx$terr, "sel", ifelse(id %in% c("ES", ccaa), "ref",
                                          ifelse(v * sentido >= 0, "f", "d")))) |>
    dplyr::arrange(v) |> dplyr::mutate(nombre = factor(nombre, levels = nombre))
  ggplot(d, aes(v, nombre, fill = tipo_b)) + geom_col(width = 0.72, show.legend = FALSE) +
    geom_text(aes(label = fmt_num(v, 1), hjust = ifelse(v >= 0, -0.15, 1.15)), size = 2.4) +
    geom_vline(xintercept = 0, colour = "#999999", linewidth = 0.3) +
    scale_fill_manual(values = c(sel = "#212121", ref = "#9E9E9E", f = col_bueno, d = col_malo)) +
    scale_x_continuous(labels = inf_num1, expand = expansion(mult = 0.22)) +
    labs(title = titulo, subtitle = paste(if (tipo == "m") "Variación mensual (%)" else "Variación anual (%)", "·", etiqueta_mes(ctx$per))) +
    inf_tema() + theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(), axis.text.y = element_text(size = 7))
}

# ── Informe completo ────────────────────────────────────────────────
generar_informe <- function(archivo, ctx) {
  abrir <- if (capabilities("cairo")) function(f) grDevices::cairo_pdf(f, width = 8.27, height = 11.69, onefile = TRUE, family = "sans")
           else function(f) grDevices::pdf(f, width = 8.27, height = 11.69, onefile = TRUE, encoding = "ISOLatin9.enc")
  abrir(archivo)
  on.exit(grDevices::dev.off(), add = TRUE)
  pag <- 0
  nueva <- function(titulo) { grid::grid.newpage(); pag <<- pag + 1; inf_cabecera(ctx, titulo, pag) }

  # 1 · Portada y resumen
  grid::grid.newpage(); pag <- 1
  if (!is.null(ctx$logo)) grid::grid.raster(ctx$logo, x = grid::unit(12, "mm"), y = grid::unit(1, "npc") - grid::unit(10, "mm"),
                                            height = grid::unit(26, "mm"), just = c("left", "top"))
  grid::grid.text("Informe del mercado de trabajo", x = grid::unit(1, "npc") - grid::unit(12, "mm"),
                  y = grid::unit(1, "npc") - grid::unit(17, "mm"), just = "right",
                  gp = grid::gpar(fontsize = 18, fontface = "bold", col = "#333333"))
  grid::grid.text(paste(nombre_terr(ctx$terr), "·", mes_largo(ctx$per)), x = grid::unit(1, "npc") - grid::unit(12, "mm"),
                  y = grid::unit(1, "npc") - grid::unit(26, "mm"), just = "right",
                  gp = grid::gpar(fontsize = 12, col = "#DD4B39", fontface = "bold"))
  grid::grid.text(paste0("Afiliación a la Seguridad Social, paro registrado, contratación y prestaciones",
                         if (hay_cmp(ctx)) paste0(" · Comparación: ", nombre_terr(ctx$comp))),
                  x = grid::unit(1, "npc") - grid::unit(12, "mm"), y = grid::unit(1, "npc") - grid::unit(33, "mm"),
                  just = "right", gp = grid::gpar(fontsize = 8.5, col = "#666666"))
  grid::grid.lines(x = grid::unit(c(10, 200), "mm"), y = grid::unit(1, "npc") - grid::unit(40, "mm"),
                   gp = grid::gpar(col = "#DD4B39", lwd = 2))
  y <- grid::unit(1, "npc") - grid::unit(50, "mm")
  grid::grid.text("Lectura del mes", x = grid::unit(12, "mm"), y = y, just = "left",
                  gp = grid::gpar(fontsize = 11, fontface = "bold", col = "#333333"))
  inf_texto(ctx$lectura, x = grid::unit(12, "mm"), y = y - grid::unit(6, "mm"), ancho_car = 118, tam = 9)
  inf_rejilla(list(celda(g_var(ctx, "afiliacion", "Afiliación · variación interanual", "a", 1), 1, 1),
                   celda(g_var(ctx, "paro", "Paro registrado · variación interanual", "a", -1), 1, 2)),
              filas = 1, arriba = 297 - 82, abajo = 12)
  grid::grid.text(paste0("Elaborado por CCOO Castilla y León a partir de datos de la TGSS y el SEPE · Generado el ",
                         format(Sys.Date(), "%d/%m/%Y"), " · Página 1"),
                  x = 0.5, y = grid::unit(6, "mm"), gp = grid::gpar(col = "#888888", fontsize = 7))

  # 2 · Panorama laboral: tabla y rankings territoriales
  nueva("Panorama laboral")
  y <- inf_tabla(ctx, grid::unit(1, "npc") - grid::unit(22, "mm"))
  alto_tabla <- 297 - 12 - grid::convertY(y, "mm", valueOnly = TRUE)
  inf_rejilla(list(
    celda(g_ranking(ctx, "afiliacion", "m", "Afiliación · variación mensual", 1), 1, 1),
    celda(g_ranking(ctx, "paro", "m", "Paro registrado · variación mensual", -1), 1, 2),
    celda(g_ranking(ctx, "afiliacion", "a", "Afiliación · variación anual", 1), 2, 1),
    celda(g_ranking(ctx, "paro", "a", "Paro registrado · variación anual", -1), 2, 2)
  ), filas = 2, arriba = alto_tabla + 16, abajo = 12)

  # 3 · Afiliación total
  nueva("Afiliación total")
  inf_rejilla(list(
    celda(g_nivel(ctx, "afiliacion", "Afiliación media", col_afil), 1, 1),
    celda(g_var(ctx, "afiliacion", "Afiliación · variación interanual", "a", 1), 1, 2),
    celda(g_peso(ctx, "peso_mujeres_afil", "Peso de las mujeres en la afiliación", "#8E44AD"), 2, 1),
    celda(g_grupos(ctx, c(afil_rg_sin_se = "R. General\nsin S.E.", afil_ctr_indef_perm = "Indefinidos\npermanentes",
                          afil_ctr_fijo_disc = "Fijos\ndiscontinuos", afil_ctr_temporal = "Temporales", afil_ctr_otros = "Otros"),
                   "Régimen General por tipo de contrato"), 2, 2),
    celda(g_grupos(ctx, c(afiliacion = "Total", afil_mujeres = "Mujeres", afil_hombres = "Hombres",
                          afil_general = "R. General", afil_autonomos = "Autónomos/as"),
                   "Afiliación por grupo"), 3, 1),
    celda(g_mapa(ctx, "afiliacion", "Afiliación media por territorio", 1), 3, 2)
  ), filas = 3, alturas = c(1, 1, 1.15))

  # 3 · Afiliación extranjera (con su propio mes de publicación)
  nueva("Afiliación extranjera")
  pe <- ctx$per_ext
  inf_rejilla(list(
    celda(g_nivel(ctx, "afil_extranjera", paste("Afiliación extranjera ·", etiqueta_mes(pe)), "#16A085", hasta = pe), 1, 1),
    celda(g_var(ctx, "afil_extranjera", "Afiliación extranjera · variación interanual", "a", 1, hasta = pe), 1, 2),
    celda(g_peso(ctx, "peso_extranjeros_afil", "Peso sobre la afiliación total", "#16A085", hasta = pe), 2, 1),
    celda(g_peso(ctx, "peso_mujeres_afil_ext", "Peso de las mujeres en la afiliación extranjera", "#8E44AD", hasta = pe), 2, 2),
    celda(g_grupos(ctx, c(afil_extranjera = "Total", afil_ext_mujeres = "Mujeres", afil_ext_ue = "Unión Europea",
                          afil_ext_no_ue = "Fuera de la UE"), "Afiliación extranjera por grupo", p = pe), 3, 1),
    celda(g_mapa(ctx, "afil_extranjera", "Afiliación extranjera por territorio", 1, p = pe), 3, 2)
  ), filas = 3, alturas = c(1, 1, 1.15))

  # 4 · Paro registrado
  nueva("Paro registrado")
  inf_rejilla(list(
    celda(g_nivel(ctx, "paro", "Paro registrado", col_paro), 1, 1),
    celda(g_var(ctx, "paro", "Paro registrado · variación interanual", "a", -1), 1, 2),
    celda(g_peso(ctx, "peso_mujeres_paro", "Peso de las mujeres en el paro", "#8E44AD"), 2, 1),
    celda(g_peso(ctx, "peso_extranjeros_paro", "Peso de extranjeros/as en el paro", "#16A085"), 2, 2),
    celda(g_grupos(ctx, c(paro = "Total", paro_mujeres = "Mujeres", paro_hombres = "Hombres",
                          paro_menores25 = "Menores de 25", paro_25ymas = "25 y más",
                          paro_espanoles = "Españoles/as", paro_extranjeros = "Extranjeros/as"),
                   "Paro registrado por grupo"), 3, 1),
    celda(g_mapa(ctx, "paro", "Paro registrado por territorio", -1), 3, 2)
  ), filas = 3, alturas = c(1, 1, 1.15))

  # 5 · Sectores y contratación
  nueva("Sectores y contratación")
  inf_rejilla(list(
    celda(g_sectores_var(ctx), 1, 1), celda(g_cuota_paro(ctx), 1, 2),
    celda(g_contratos(ctx), 2, 1),
    celda(g_peso(ctx, "temporalidad", "Temporalidad de la contratación", "#FD8D3C"), 2, 2),
    celda(g_var(ctx, "contratos", "Contratos · variación interanual", "a", 1), 3, 1),
    celda(g_peso(ctx, "peso_indefinidos", "Contratos indefinidos sobre el total", "#2CA25F"), 3, 2)
  ), filas = 3)

  # 6 · Prestaciones
  nueva("Prestaciones por desempleo")
  inf_rejilla(list(
    celda(g_nivel(ctx, "prestaciones", "Total de personas beneficiarias", "#1F5A96"), 1, 1),
    celda(g_var(ctx, "prestaciones", "Personas beneficiarias · variación interanual", "a", 0), 1, 2),
    celda(g_prest_estructura(ctx), 2, 1),
    celda(g_peso(ctx, "peso_contributiva", "Peso de la prestación contributiva", "#1F5A96"), 2, 2)
  ), filas = 2, alturas = c(1, 1), abajo = 110)
  y <- grid::unit(100, "mm")
  grid::grid.text("Notas metodológicas", x = grid::unit(12, "mm"), y = y, just = "left",
                  gp = grid::gpar(fontsize = 11, fontface = "bold", col = "#333333"))
  inf_texto(c(
    "Fuentes: afiliación media mensual a la Seguridad Social (TGSS) y datos de avance de paro registrado, contratos y prestaciones (SEPE). La afiliación extranjera se publica a mediados de mes, por eso puede ir un mes por detrás.",
    "Todo se calcula por provincia y se suma a comunidad autónoma y a España. Si falta una provincia en un mes, el total de ese territorio queda vacío.",
    "En los porcentajes de reparto (pesos, temporalidad) las variaciones se expresan en puntos. En los gráficos de volumen, el territorio de comparación se dibuja con su propia escala en el eje derecho.",
    "Sectores: la afiliación incluye el Régimen General (con los sistemas especiales agrario y de hogar) y Autónomos; quedan fuera Mar y Carbón. El paro por sector es el del último empleo.",
    "Cambio de CNAE: hasta diciembre de 2025 la actividad se clasifica con la CNAE-2009 y desde enero de 2026 con la CNAE-2025. No se comparan periodos con clasificaciones distintas: en 2026 la variación por sector se mide desde enero de 2026.",
    "Mapas: variación interanual por comunidad autónoma o por provincia, según el tipo de análisis elegido; en verde, evolución favorable y en rojo, desfavorable. Las Islas Canarias aparecen desplazadas."),
    x = grid::unit(12, "mm"), y = y - grid::unit(6, "mm"), ancho_car = 125, tam = 8, color = "#444444")

  invisible(archivo)
}
