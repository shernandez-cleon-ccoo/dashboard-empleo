# ══════════════════════════════════════════════════════════════════════
#  UTILIDADES DE LA APP: formato en castellano, textos y gráficos
# ══════════════════════════════════════════════════════════════════════

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || (length(a) == 1 && is.na(a))) b else a

meses_corto <- c("ene", "feb", "mar", "abr", "may", "jun", "jul", "ago", "sep", "oct", "nov", "dic")
meses_largo <- c("enero", "febrero", "marzo", "abril", "mayo", "junio", "julio",
                 "agosto", "septiembre", "octubre", "noviembre", "diciembre")

etiqueta_mes <- function(d) paste0(meses_corto[as.integer(format(d, "%m"))], "-", format(d, "%y"))
str_mes      <- function(d) paste(meses_largo[as.integer(format(d, "%m"))], format(d, "%Y"))
#' "septiembre", o "diciembre de 2025" si el año no es el del mes de referencia
mes_corto_ref <- function(d, ref) {
  m <- meses_largo[as.integer(format(d, "%m"))]
  if (format(d, "%Y") == format(ref, "%Y")) m else paste(m, "de", format(d, "%Y"))
}
mes_largo    <- function(d) paste(meses_largo[as.integer(format(d, "%m"))], "de", format(d, "%Y"))

fmt_num <- function(x, dec = 0) {
  ifelse(is.na(x), "–", formatC(round(x, dec), format = "f", digits = dec, big.mark = ".", decimal.mark = ","))
}
fmt_signo <- function(x, dec = 0, sufijo = "") {
  ifelse(is.na(x), "–", paste0(ifelse(x > 0, "+", ifelse(x < 0, "−", "")), fmt_num(abs(x), dec), sufijo))
}

info_ind <- function(ind) catalogo_indicadores[match(ind, catalogo_indicadores$id), ]
etiqueta_ind <- function(ind) {
  e <- catalogo_indicadores$etiqueta[match(ind, catalogo_indicadores$id)]
  ifelse(is.na(e), ind, e)
}
es_ratio <- function(ind) catalogo_indicadores$tipo[match(ind, catalogo_indicadores$id)] %in% "ratio"

nombre_terr <- function(id) territorios$nombre[match(id, territorios$id)]
en_terr     <- function(id) paste("en", nombre_terr(id))

# Opciones de territorio agrupadas para selectize
#' Opciones de territorio según el tipo de análisis
#'   nac  → solo España
#'   ccaa → comunidades autónomas (con España, si incluir_es)
#'   prov → provincias (con España y comunidades, si incluir_es)
# Opciones del selector de territorio. Para el de comparación (incluir_es = TRUE): sin el
# territorio ya elegido (excluir) y con «Sin comparación» al principio.
opciones_territorio <- function(tipo = "todo", incluir_es = FALSE, excluir = NULL) {
  # Orden alfabético español (Ávila con la A, no al final)
  alfa <- function(d) d[stringi::stri_order(d$nombre, opts_collator = stringi::stri_opts_collator(locale = "es")), ]
  ca <- dplyr::filter(territorios, nivel == "Comunidad autónoma", !id %in% excluir) |> alfa()
  pr <- dplyr::filter(territorios, nivel == "Provincia", !id %in% excluir) |> alfa()
  # «Sin comparación» y «España» como opciones sueltas, sin encabezado de grupo
  es <- c(if (incluir_es) list("Sin comparación" = "NINGUNO"), if (!"ES" %in% excluir) list("España" = "ES"))
  l_ca <- list("Comunidades autónomas" = stats::setNames(ca$id, ca$nombre))
  l_pr <- list("Provincias" = stats::setNames(pr$id, pr$nombre))
  switch(tipo,
         nac  = c("España" = "ES"),
         ccaa = if (incluir_es) c(es, l_ca) else stats::setNames(ca$id, ca$nombre),
         prov = if (incluir_es) c(es, l_ca, l_pr) else stats::setNames(pr$id, pr$nombre),
         c(es, l_ca, l_pr))
}
tipo_de <- function(id) if (id == "ES") "nac" else if (startsWith(id, "CA")) "ccaa" else "prov"

# ── Desglose: qué territorios salen en mapas, rankings y dispersión ──
ccaa_de <- function(id) if (startsWith(id, "PR")) territorios$padre[territorios$id == id] else if (startsWith(id, "CA")) id else NA_character_
provincias_de <- function(ca) territorios$id[territorios$padre %in% ca & territorios$nivel == "Provincia"]
# Opciones según el territorio (la primera, por defecto)
opciones_desglose <- function(id) {
  ca <- ccaa_de(id); varias <- !is.na(ca) && length(provincias_de(ca)) > 1
  # Nombres abreviados para que la opción quepa en una línea del menú lateral
  corto <- c(CA08 = "C.-La Mancha", CA10 = "C. Valenciana")
  pc <- if (varias) stats::setNames("prov_ca", paste("Provincias de", if (ca %in% names(corto)) corto[[ca]] else nombre_terr(ca)))
  if (id == "ES") c("Comunidades autónomas" = "ccaa", "Provincias" = "prov")
  else if (startsWith(id, "CA")) c(pc, "Comunidades autónomas" = "ccaa", if (!varias) c("Todas las provincias de España" = "prov"))
  else c(pc, "Todas las provincias de España" = "prov", if (!varias) c("Comunidades autónomas" = "ccaa"))
}
# ids: territorios que se muestran; refs: referencias en gris (la comunidad y España);
# marcar: lo que se destaca (el territorio elegido o, por comunidades, su comunidad)
vista_desglose <- function(id, des = NULL) {
  ops <- opciones_desglose(id); if (is.null(des) || !des %in% ops) des <- unname(ops[1])
  ca <- ccaa_de(id)
  switch(des,
    ccaa = list(des = des, nivel = "ccaa", ids = territorios$id[territorios$nivel == "Comunidad autónoma"], refs = "ES",
                ambito = NULL, marcar = if (id == "ES") character() else ca, texto = "comunidades"),
    prov = list(des = des, nivel = "prov", ids = territorios$id[territorios$nivel == "Provincia"], refs = "ES", ambito = NULL,
                marcar = if (startsWith(id, "PR")) id else if (startsWith(id, "CA")) provincias_de(ca) else character(),
                texto = "provincias"),
    prov_ca = list(des = des, nivel = "prov", ids = provincias_de(ca), refs = c(ca, "ES"), ambito = ca,
                   marcar = if (startsWith(id, "PR")) id else character(), texto = paste("provincias de", nombre_terr(ca))))
}

opciones_indicadores <- function(ids = catalogo_indicadores$id) {
  cat <- dplyr::filter(catalogo_indicadores, id %in% ids)
  split(stats::setNames(cat$id, cat$etiqueta), factor(cat$grupo, levels = unique(cat$grupo)))
}

# ── Colores ─────────────────────────────────────────────────────────
col_afil  <- "#1F5A96"
col_paro  <- "#C8102E"
col_comp  <- "#7F7F7F"
col_bueno <- "#2E8B57"
col_malo  <- "#D9534F"
paleta    <- c("#1F5A96", "#C8102E", "#F39C12", "#2E8B57", "#8E44AD", "#16A085", "#7F7F7F", "#D35400")
col_sector <- c(Agricultura = "#90C057", Industria = "#F14444", Construcción = "#4578B5",
                Servicios = "#F39C12", `Sin empleo anterior` = "#D13CA3")

color_variacion <- function(x, sentido) {
  dplyr::case_when(is.na(x) | sentido == 0 ~ "#9E9E9E",
                   x * sentido >= 0 ~ col_bueno,
                   TRUE ~ col_malo)
}

# ── Plotly: maquetación común ───────────────────────────────────────
#' ¿Se está dibujando para una pantalla de móvil? (lo avisa el navegador con input$movil)
es_movil <- function() {
  d <- shiny::getDefaultReactiveDomain()
  !is.null(d) && isTRUE(d$input$movil)
}

eje_meses <- function(fechas, max_marcas = 7) {
  if (es_movil()) max_marcas <- min(max_marcas, 5)
  f <- sort(unique(fechas))
  if (!length(f)) return(list(title = ""))
  paso <- max(1, ceiling(length(f) / max_marcas))
  sel <- f[seq(length(f), 1, by = -paso)]
  # Marcas «ene-26» con tickformat (no ticktext: con ticktext, la etiqueta emergente de los
  # meses que caen en una marca salía como «ene-26» y la del resto como «enero 2026»)
  # Marcas automáticas (nticks como máximo): plotly elige cuántas caben según el ancho del gráfico
  list(title = "", tickmode = "auto", nticks = max_marcas, tickformat = "%b-%y", hoverformat = "%B %Y",   # «mayo 2026»
       tickangle = 0, tickfont = list(size = if (es_movil()) 10 else 11.5))
}

maquetar <- function(p, titulo = NULL, eje_y = "", fechas = NULL, formato_y = NULL, ...) {
  # Porcentajes y puntos: un decimal en las etiquetas del eje
  formato_y <- formato_y %||% (if (grepl("%|pp|puntos", eje_y) || grepl("\\(%\\)|%\\)", titulo %||% "")) ",.1f" else ",.0f")
  p |>
    plotly::layout(
      title = if (!is.null(titulo)) list(text = titulo_movil(titulo), x = 0.01, xanchor = "left", font = list(size = if (es_movil()) 13 else 15)),
      separators = ",.",
      xaxis = if (!is.null(fechas)) eje_meses(fechas) else list(title = ""),
      yaxis = list(title = eje_y, tickformat = formato_y, zeroline = TRUE, zerolinecolor = "#BDBDBD"),
      legend = list(orientation = "h", x = 0, y = -0.18),
      hovermode = "x unified",
      margin = if (es_movil()) list(t = if (is.null(titulo)) 20 else if (grepl("<br>", titulo_movil(titulo))) 62 else 45, l = 42, r = 8, b = 30)
               else list(t = if (is.null(titulo)) 20 else 50, l = 60, r = 30, b = 40),
      font = list(family = "Arial, Helvetica, sans-serif"),
      ...
    ) |>
    plotly::config(displayModeBar = FALSE)
}

grafico_vacio <- function(msg = "Sin datos para esta selección") {
  plotly::plot_ly(x = 0, y = 0, type = "scatter", mode = "markers", marker = list(opacity = 0),
                  hoverinfo = "skip") |>
    plotly::layout(xaxis = list(visible = FALSE), yaxis = list(visible = FALSE),
                   annotations = list(list(text = msg, showarrow = FALSE, font = list(size = 15, color = "#777")))) |>
    plotly::config(displayModeBar = FALSE)
}

#' Añade una línea con tooltip en castellano
linea <- function(p, d, nombre, color, dec = 0, dash = "solid", eje = "y", sufijo = "") {
  plotly::add_trace(p, data = d, x = ~periodo, y = ~y, type = "scatter", mode = if (nrow(d) > 60) "lines" else "lines+markers",
                    name = nombre, yaxis = eje,
                    line = list(color = color, width = 2.4, dash = dash),
                    marker = list(color = color, size = 5),
                    hovertemplate = paste0(nombre, ": %{y:,.", dec, "f}", sufijo, "<extra></extra>"))
}

barras <- function(p, d, nombre, color, dec = 0, eje = "y", sufijo = "") {
  plotly::add_trace(p, data = d, x = ~periodo, y = ~y, type = "bar", name = nombre, yaxis = eje,
                    marker = list(color = color),
                    hovertemplate = paste0(nombre, ": %{y:,.", dec, "f}", sufijo, "<extra></extra>"))
}

# ── Paneles pequeños: una serie por panel, cada uno con su propio eje ──
#' series: lista con nombre -> data.frame(periodo, y). Sirve cuando las
#' series tienen escalas muy distintas (sectores, edad, tipos de prestación).
paneles <- function(series, colores = paleta, ncol = 2, dec = 0, sufijo = "", formato = if (grepl("%", sufijo)) ",.1f" else ",.0f") {
  # Fuera las series vacías o siempre a cero (p. ej. subsidio agrario fuera de Andalucía y Extremadura)
  series <- series[vapply(series, function(d) !is.null(d) && nrow(d) > 0 && any(d$y != 0, na.rm = TRUE), logical(1))]
  if (!length(series)) return(grafico_vacio())
  graficos <- lapply(seq_along(series), function(k) {
    nombre <- names(series)[k]
    col <- colores[(k - 1) %% length(colores) + 1]; d <- series[[k]]
    r <- range(d$y, na.rm = TRUE); r <- r + diff(r) * c(-0.08, 0.08)
    plotly::plot_ly() |>
      # Área suave bajo la línea, como en los gráficos de nivel
      plotly::add_trace(data = d, x = ~periodo, y = ~y, type = "scatter", mode = "lines", fill = "tozeroy",
                        line = list(width = 0), fillcolor = paste0(col, "1F"), hoverinfo = "skip", showlegend = FALSE) |>
      linea(d, nombre, col, dec = dec, sufijo = sufijo) |>
      plotly::layout(
        yaxis = list(tickformat = formato, title = "", range = r),
        annotations = list(list(text = paste0("<b>", nombre, "</b>"), x = 0, xref = "paper", xanchor = "left",
                                y = 1.12, yref = "paper", showarrow = FALSE, font = list(size = 12.5))))
  })
  nfil <- ceiling(length(graficos) / ncol)
  fechas <- do.call(c, lapply(series, `[[`, "periodo"))
  mh <- if (es_movil()) 0.09 else 0.05
  plotly::subplot(graficos, nrows = nfil, shareX = FALSE, titleY = FALSE,
                  margin = c(mh, mh, if (nfil > 1) 0.16 else 0.1, if (nfil > 1) 0.08 else 0.06)) |>
    plotly::layout(showlegend = FALSE, separators = ",.", hovermode = "x unified",
                   margin = list(t = 40, l = 60, r = 20, b = 40),
                   font = list(family = "Arial, Helvetica, sans-serif")) |>
    (\(p) { # mismas marcas de mes en todos los ejes x
      ex <- eje_meses(fechas, max_marcas = if (es_movil()) 2 else if (ncol >= 2) 4 else 7)
      ex$tickangle <- 0
      for (i in seq_along(graficos)) {
        p$x$layout[[if (i == 1) "xaxis" else paste0("xaxis", i)]][c("tickmode", "nticks", "tickformat", "tickangle", "hoverformat", "tickfont")] <- ex[c("tickmode", "nticks", "tickformat", "tickangle", "hoverformat", "tickfont")]
        if (es_movil()) p$x$layout[[if (i == 1) "yaxis" else paste0("yaxis", i)]]$tickfont <- list(size = 9.5)
      }
      p
    })() |>
    plotly::config(displayModeBar = FALSE)
}

# ── Mapas (contornos precalculados en data/geo.rds) ──────────────────
#' valores: data.frame(id, v). nivel: "ccaa" o "prov".
#' divergente = TRUE para variaciones (centrado en 0); FALSE para tasas.
#' Escala de color de los mapas: va del mínimo al máximo de los datos, redondeados
#' hacia fuera a valores «limpios». En las variaciones, si el rango incluye el 0,
#' el blanco queda en el 0 (verde = favorable, rojo = desfavorable); si todos los
#' valores tienen el mismo signo, el color va de claro a intenso.
escala_mapa <- function(v, divergente = TRUE, sentido = 1) {
  # Sin sentido bueno/malo (contratos, prestaciones), la misma escala azul que los pesos
  if (isTRUE(sentido == 0)) divergente <- FALSE
  v <- v[is.finite(v)]
  marcas <- pretty(v, n = 5)
  dominio <- range(marcas)
  if (diff(dominio) == 0) dominio <- dominio + c(-1, 1)
  claro <- function(col) grDevices::colorRampPalette(c("#F7F7F7", col))(5)[2]
  if (divergente) {
    extremos <- if (sentido > 0) c(col_malo, col_bueno) else if (sentido < 0) c(col_bueno, col_malo) else c("#5E3C99", "#E66101")
    # Verde o rojo según el signo de la variación (sin blanco en medio): el color
    # dice si sube o baja y la intensidad, cuánto
    if (dominio[1] < 0 && dominio[2] > 0) {
      z <- -dominio[1] / diff(dominio)
      cols <- c(extremos[1], claro(extremos[1]), claro(extremos[2]), extremos[2]); pos <- c(0, z - 1e-6, z, 1)
    } else if (dominio[1] >= 0) {
      cols <- c(claro(extremos[2]), extremos[2]); pos <- c(0, 1)
    } else {
      cols <- c(extremos[1], claro(extremos[1])); pos <- c(0, 1)
    }
  } else {
    cols <- c("#EEF3FA", "#9DB9DA", "#1F5A96"); pos <- c(0, 0.5, 1)
  }
  rampa <- scales::gradient_n_pal(cols, pos)
  list(dominio = dominio, cols = cols, pos = pos, marcas = marcas,
       pal = function(x) rampa(scales::rescale(pmin(pmax(x, dominio[1]), dominio[2]), from = dominio)))
}

mapa_territorios <- function(geo, nivel, valores, sentido = 1, divergente = TRUE, dec = 1, sufijo = " %",
                             resaltar = NULL, valor_es = NULL, titulo = NULL, solo = NULL) {
  if (is.null(geo)) return(grafico_vacio("Faltan los contornos de los mapas (data/geo.rds)"))
  g <- geo[[nivel]]
  # Solo una parte (las provincias de una comunidad): el mapa se amplía a esa zona
  if (!is.null(solo)) {
    g$poligonos <- g$poligonos[g$poligonos$id %in% solo, ]
    g$etiquetas <- g$etiquetas[g$etiquetas$id %in% solo, ]
    if (!is.null(g$rejilla)) g$rejilla <- g$rejilla[g$rejilla$id %in% solo, ]
    valores <- valores[valores$id %in% solo, ]
  }
  valores <- valores[!is.na(valores$v), ]
  if (!nrow(valores)) return(grafico_vacio())

  esc <- escala_mapa(valores$v, divergente, sentido)
  dominio <- esc$dominio
  rellenos <- setNames(esc$pal(valores$v), valores$id)
  textos <- setNames(paste0("<b>", nombre_terr(valores$id), "</b><br>",
                            if (divergente) fmt_signo(valores$v, dec) else fmt_num(valores$v, dec), sufijo), valores$id)

  p <- plotly::plot_ly()
  for (i in unique(g$poligonos$id)) {
    d <- g$poligonos[g$poligonos$id == i, ]
    p <- plotly::add_trace(p, x = d$x, y = d$y, type = "scatter", mode = "lines", fill = "toself",
                           fillcolor = if (is.na(rellenos[i])) "#E0E0E0" else rellenos[[i]],
                           line = list(color = "white", width = 0.7),
                           hoverinfo = "skip", showlegend = FALSE)
  }
  for (r in intersect(resaltar, g$poligonos$id)) {
    d <- g$poligonos[g$poligonos$id == r, ]
    p <- plotly::add_trace(p, x = d$x, y = d$y, type = "scatter", mode = "lines",
                           line = list(color = "#212121", width = 2.2), hoverinfo = "skip", showlegend = FALSE)
  }
  # Etiqueta emergente en cualquier punto del territorio: rejilla de puntos invisibles
  # dentro de cada uno (el «hover» sobre rellenos de plotly solo salta en algunas zonas)
  if (!is.null(g$rejilla)) {
    r <- g$rejilla[g$rejilla$id %in% names(textos), ]
    p <- plotly::add_trace(p, x = r$x, y = r$y, type = "scatter", mode = "markers",
                           marker = list(size = 6, color = "rgba(0,0,0,0)"), text = unname(textos[r$id]),
                           hovertemplate = "%{text}<extra></extra>", showlegend = FALSE)
  }
  caja <- geo$caja_canarias
  if (is.null(solo)) p <- plotly::add_trace(p, x = caja$x, y = caja$y, type = "scatter", mode = "lines",
                         line = list(color = "#9E9E9E", width = 1), hoverinfo = "skip", showlegend = FALSE)
  et <- merge(g$etiquetas, valores, by = "id")
  p <- plotly::add_trace(p, data = et, x = ~x, y = ~y, type = "scatter", mode = "text",
                         # En el mapa ampliado de una comunidad, nombre de la provincia y dato, más grandes
                         text = if (!is.null(solo)) paste0("<b>", nombre_terr(et$id), "</b><br>", if (divergente) fmt_signo(et$v, dec) else fmt_num(et$v, dec))
                                else paste0(ifelse(et$id %in% c("CA18", "CA19"), paste0(nombre_terr(et$id), " "), ""),
                                            if (divergente) fmt_signo(et$v, dec) else fmt_num(et$v, dec)),
                         hoverinfo = "skip", showlegend = FALSE,
                         textfont = list(size = if (!is.null(solo)) (if (es_movil()) 9.5 else 12.5)
                                                else if (es_movil()) (if (nivel == "ccaa") 8.5 else 6.5) else if (nivel == "ccaa") 11 else 8.5,
                                         color = "#212121"))
  # Traza invisible solo para dibujar la escala de color
  p <- plotly::add_trace(p, x = et$x[1], y = et$y[1], type = "scatter", mode = "markers", hoverinfo = "skip",
                         showlegend = FALSE,
                         marker = list(opacity = 0, color = dominio[1], cmin = dominio[1], cmax = dominio[2],
                                       colorscale = Map(list, esc$pos, esc$cols),
                                       showscale = TRUE,
                                       colorbar = if (es_movil()) list(title = "", ticksuffix = sufijo, orientation = "h", x = 0.5, xanchor = "center",
                                                                        y = -0.02, yanchor = "top", len = 0.9, thickness = 9, tickvals = esc$marcas,
                                                                        tickfont = list(size = 9.5), tickformat = paste0(",.", dec, "f")) else
                                                  list(title = "", ticksuffix = sufijo, orientation = "h", x = 0.5, xanchor = "center",
                                                       y = 0, yanchor = "top", len = 0.7, thickness = 11, tickvals = esc$marcas,
                                                       tickformat = paste0(",.", dec, "f"))))
  anot <- list()
  if (!is.null(valor_es) && !is.na(valor_es)) {
    # Junto al mapa, en el Mediterráneo (al sur de Baleares), en coordenadas del propio mapa
    # Pegada al mapa: en la esquina de su contorno más vacía (sin contar Canarias, que va en recuadro)
    pg <- g$poligonos[!is.na(g$poligonos$x), ]
    base <- pg[!pg$id %in% c("CA05", "PR35", "PR38"), ]
    bx <- range(base$x); by <- range(base$y); ax <- diff(bx) * 0.22; ay <- diff(by) * 0.22
    esquinas <- list(c(2, 2, 1, 1), c(1, 2, 0, 1), c(2, 1, 1, 0), c(1, 1, 0, 0))  # (x, y, xanchor dcha, yanchor arriba)
    ocup <- vapply(esquinas, function(e) {
      cx <- bx[e[1]]; cy <- by[e[2]]
      px <- c(pg$x, if (is.null(solo)) geo$caja_canarias$x); py <- c(pg$y, if (is.null(solo)) geo$caja_canarias$y)
      sum(abs(px - cx) < ax & abs(py - cy) < ay, na.rm = TRUE)
    }, numeric(1))
    e <- esquinas[[which.min(ocup)]]
    anot <- list(c(list(x = bx[e[1]], y = by[e[2]], xref = "x", yref = "y",
                        xanchor = if (e[3] == 1) "right" else "left", yanchor = if (e[4] == 1) "top" else "bottom"),
                   list(showarrow = FALSE,
                      text = paste0("<b>España</b><br>", if (divergente) fmt_signo(valor_es, dec) else fmt_num(valor_es, dec), sufijo),
                      bgcolor = "rgba(255,255,255,0.9)", bordercolor = "#424242", borderwidth = 1,
                      font = list(size = if (es_movil()) 10.5 else 13))))
  }
  plotly::layout(p,
                 title = if (!is.null(titulo)) list(text = titulo_movil(titulo), x = 0.01, xanchor = "left", font = list(size = if (es_movil()) 12.5 else 15)),
                 xaxis = list(visible = FALSE, fixedrange = TRUE,
                              range = range(c(g$poligonos$x, if (is.null(solo)) geo$caja_canarias$x), na.rm = TRUE) + c(-0.3, 0.3)),
                 yaxis = list(visible = FALSE, scaleanchor = "x", scaleratio = 1.25, fixedrange = TRUE),
                 annotations = anot, separators = ",.", hovermode = "closest", hoverdistance = 10,
                 margin = list(l = 0, r = 0, t = if (is.null(titulo)) 10 else 45, b = 45),
                 plot_bgcolor = "white", paper_bgcolor = "white") |>
    plotly::config(displayModeBar = FALSE)
}

#' Línea vertical en enero de 2026 (cambio CNAE-2009 → CNAE-2025) en cada eje x del gráfico
marca_cnae <- function(p) {
  p <- plotly::plotly_build(p)
  ejes <- grep("^xaxis", names(p$x$layout), value = TRUE)
  rango <- range(do.call(c, lapply(p$x$data, function(t) as.Date(t$x))), na.rm = TRUE)
  if (!length(ejes) || !all(is.finite(rango)) || cambio_cnae <= rango[1] || cambio_cnae > rango[2]) return(p)
  x <- format(cambio_cnae - 15)                     # entre diciembre y enero
  xs <- sub("axis", "", ejes)
  p$x$layout$shapes <- c(p$x$layout$shapes, lapply(xs, function(xr) list(
    type = "line", xref = xr, yref = paste(sub("x", "y", xr), "domain"), x0 = x, x1 = x, y0 = 0, y1 = 1,
    line = list(color = "#888", dash = "dash", width = 1))))
  p$x$layout$annotations <- c(p$x$layout$annotations, list(list(
    text = "Línea discontinua: cambio a la CNAE-2025 (enero de 2026)", x = 1, xref = "paper", xanchor = "right",
    y = -0.12, yref = "paper", showarrow = FALSE, font = list(size = 11, color = "#666"))))
  p
}

#' Idioma de plotly: meses en castellano y en minúscula en las etiquetas emergentes.
#' Se registra en el navegador con este script (va en la UI de la app).
script_locale_plotly <- function() htmltools::attachDependencies(htmltools::tags$script(htmltools::HTML("
  (function registrar() {
    if (!window.Plotly) { return setTimeout(registrar, 50); }
    Plotly.register({moduleType: 'locale', name: 'es-cyl', dictionary: {}, format: {
      days: ['domingo','lunes','martes','miércoles','jueves','viernes','sábado'],
      shortDays: ['dom','lun','mar','mié','jue','vie','sáb'],
      months: ['enero','febrero','marzo','abril','mayo','junio','julio','agosto','septiembre','octubre','noviembre','diciembre'],
      shortMonths: ['ene','feb','mar','abr','may','jun','jul','ago','sep','oct','nov','dic'],
      date: '%d/%m/%Y', decimal: ',', thousands: '.'
    }});
    Plotly.setPlotConfig({locale: 'es-cyl'});
  })();
")),
  # plotly.js se carga ya con la página (y no con el primer gráfico) para que el idioma
  # esté registrado antes de dibujar nada
  c(tryCatch(list(plotly:::plotlyMainBundle()), error = function(e) list()), htmlwidgets::getDependency("plotly", "plotly")))

#' En móvil, parte en dos líneas los títulos largos (por el primer « · ») para que no se corten
titulo_movil <- function(t) {
  if (is.null(t) || !es_movil() || nchar(t) <= 34 || !grepl(" · ", t, fixed = TRUE)) return(t)
  sub(" · ", "<br>", t, fixed = TRUE)
}

#' Barras agrupadas por categoría: verticales en ordenador y horizontales en móvil
#' (en pantalla estrecha los nombres de las categorías no caben debajo de las barras).
#' series: lista de list(nombre, v, color), con v en el orden de cats.
barras_categorias <- function(cats, series, titulo, sufijo = " %", dec_hover = 1) {
  movil <- es_movil()
  todos <- unlist(lapply(series, `[[`, "v"))
  rango <- range(c(0, todos), na.rm = TRUE)
  p <- plotly::plot_ly()
  for (s in series) {
    # En la barra, el número sin «%» (ya lo dice el título): cabe mejor con media pantalla
    txt <- fmt_signo(s$v, if (sufijo == "") 0 else 1)
    # Si la serie trae la variación en personas (s$abs), va en la etiqueta emergente
    cd <- if (!is.null(s$abs)) paste0(fmt_signo(s$v, 1, sufijo), " · ", fmt_signo(s$abs, 0), " personas") else
      fmt_signo(s$v, dec_hover, sufijo)
    hov <- paste0(s$nombre, ": %{customdata}<extra></extra>")
    p <- if (movil)
      plotly::add_bars(p, y = factor(cats, levels = rev(cats)), x = s$v, orientation = "h", name = s$nombre,
                       marker = list(color = s$color), text = txt, textposition = "outside", cliponaxis = FALSE,
                       textfont = list(size = 10), customdata = cd, hovertemplate = hov)
    else
      plotly::add_bars(p, x = factor(cats, levels = cats), y = s$v, name = s$nombre,
                       marker = list(color = s$color), text = txt, textposition = "outside", cliponaxis = FALSE,
                       textfont = list(size = 10.5), customdata = cd, hovertemplate = hov)
  }
  fmt <- if (sufijo == "") ",.0f" else ",.1f"
  p <- maquetar(p, titulo, eje_y = if (movil || sufijo == "") "" else "%", formato_y = fmt)
  if (movil) {
    pad <- diff(rango) * c(if (rango[1] < 0) 0.45 else 0.02, 0.35)
    plotly::layout(p, barmode = "group", hovermode = "y unified",
                   xaxis = list(title = "", tickformat = fmt, range = rango + c(-1, 1) * pad, zeroline = TRUE,
                                zerolinecolor = "#9E9E9E", tickfont = list(size = 10)),
                   yaxis = list(title = "", tickformat = NULL, tickfont = list(size = 11)),
                   legend = list(orientation = "h", x = 0, y = -0.08), margin = list(t = 60, l = 105, r = 10, b = 30))
  } else {
    plotly::layout(p, barmode = "group", hovermode = "x unified",
                   xaxis = list(tickangle = 0, tickfont = list(size = if (length(cats) >= 7) 10.5 else 12)),
                   # Hueco arriba y abajo para las etiquetas de las barras (que no pisen los nombres)
                   yaxis = list(range = rango + diff(rango) * c(if (rango[1] < 0) -0.2 else 0, 0.18)),
                   margin = list(t = 70, b = 50))
  }
}
