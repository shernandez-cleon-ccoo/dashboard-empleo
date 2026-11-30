# ══════════════════════════════════════════════════════════════════════
#  UTILIDADES DE LA APP: formato en castellano, textos y gráficos
# ══════════════════════════════════════════════════════════════════════

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || (length(a) == 1 && is.na(a))) b else a

meses_corto <- c("ene", "feb", "mar", "abr", "may", "jun", "jul", "ago", "sep", "oct", "nov", "dic")
meses_largo <- c("enero", "febrero", "marzo", "abril", "mayo", "junio", "julio",
                 "agosto", "septiembre", "octubre", "noviembre", "diciembre")

etiqueta_mes <- function(d) paste0(meses_corto[as.integer(format(d, "%m"))], "-", format(d, "%y"))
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
opciones_territorio <- function() {
  ca <- dplyr::filter(territorios, nivel == "Comunidad autónoma") |> dplyr::arrange(nombre)
  pr <- dplyr::filter(territorios, nivel == "Provincia") |> dplyr::arrange(nombre)
  list("España" = c("España" = "ES"),
       "Comunidades autónomas" = stats::setNames(ca$id, ca$nombre),
       "Provincias" = stats::setNames(pr$id, pr$nombre))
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
eje_meses <- function(fechas) {
  f <- sort(unique(fechas))
  if (!length(f)) return(list(title = ""))
  paso <- max(1, ceiling(length(f) / 15))
  sel <- f[seq(length(f), 1, by = -paso)]
  list(title = "", tickvals = sel, ticktext = etiqueta_mes(sel), hoverformat = "%m/%Y",
       tickangle = if (length(sel) > 10) -45 else 0)
}

maquetar <- function(p, titulo = NULL, eje_y = "", fechas = NULL, formato_y = ",.0f", ...) {
  p |>
    plotly::layout(
      title = if (!is.null(titulo)) list(text = titulo, x = 0.01, xanchor = "left", font = list(size = 15)),
      separators = ",.",
      xaxis = if (!is.null(fechas)) eje_meses(fechas) else list(title = ""),
      yaxis = list(title = eje_y, tickformat = formato_y, zeroline = TRUE, zerolinecolor = "#BDBDBD"),
      legend = list(orientation = "h", x = 0, y = -0.18),
      hovermode = "x unified",
      margin = list(t = if (is.null(titulo)) 20 else 50, l = 60, r = 30, b = 40),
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
  plotly::add_trace(p, data = d, x = ~periodo, y = ~y, type = "scatter", mode = "lines+markers",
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
