# ══════════════════════════════════════════════════════════════════════
#  MERCADO DE TRABAJO · AFILIACIÓN (TGSS) Y PARO REGISTRADO (SEPE)
#  CCOO Castilla y León
#
#  Al arrancar, la app muestra los datos de data/panel.rds y comprueba en
#  segundo plano si TGSS y SEPE han publicado un mes nuevo. Si lo han
#  hecho, lo descarga y la app se refresca sola, sin bloquear a nadie.
# ══════════════════════════════════════════════════════════════════════

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(plotly)
  library(dplyr)
  library(tidyr)
  library(lubridate)
})

# Títulos de los gráficos: lo que se mide, en oscuro; debajo, en gris y pequeño, el
# territorio y el mes («Afiliación media» / «Castilla y León · nov-26»)
titulo_jerarquico <- function(p) {
  t <- p$x$layout$title
  txt <- if (is.list(t)) t$text else t
  if (is.null(txt) || !nzchar(txt) || grepl("<span", txt, fixed = TRUE)) return(p)
  partes <- trimws(strsplit(gsub("<br>", " · ", txt, fixed = TRUE), " · ", fixed = TRUE)[[1]])
  es_sub <- grepl("^[a-z]{3}-\\d{2}$", partes) | partes %in% territorios$nombre
  if (!any(es_sub) || all(es_sub)) {
    principal <- paste(partes, collapse = " · "); sub <- NULL
  } else {
    principal <- paste(partes[!es_sub], collapse = " · "); sub <- paste(partes[es_sub], collapse = " · ")
  }
  movil <- isTRUE(shiny::getDefaultReactiveDomain()$input$movil)
  if (movil) principal <- titulo_movil(principal)
  p$x$layout$title <- list(
    text = paste0("<b>", principal, "</b>",
                  if (!is.null(sub)) paste0("<br><span style='font-size:", if (movil) 11.5 else 12.5, "px;color:#6B7780'>", sub, "</span>")),
    x = 0.01, xanchor = "left",
    font = list(size = if (movil) 13.5 else 15, color = "#1C2B33"))
  lineas <- 1 + lengths(regmatches(principal, gregexpr("<br>", principal))) + !is.null(sub)
  p$x$layout$margin$t <- max(p$x$layout$margin$t %||% 0, 24 + 22 * lineas)
  p
}

# Estilo común de todos los gráficos (como el prototipo web): rejilla muy suave, sin líneas
# de eje, etiquetas grises, líneas suavizadas sin puntos, barras con aire y etiqueta emergente
# blanca tipo tarjeta
estilo_moderno <- function(p) {
  for (e in grep("^[xy]axis[0-9]*$", names(p$x$layout), value = TRUE)) {
    ax <- p$x$layout[[e]]
    if (isFALSE(ax$visible)) next
    ax$gridcolor <- "#EEF1F4"; ax$showline <- FALSE; ax$ticks <- ""
    # Ejes de meses sin rejilla vertical
    if (identical(ax$tickformat, "%b-%y")) ax$showgrid <- FALSE
    # Sin «%» como título del eje: ya lo dice el título del gráfico
    tt <- if (is.list(ax$title)) ax$title$text else ax$title
    if (!is.null(tt) && trimws(tt) %in% c("%", "pp")) ax$title <- ""
    ax$zerolinecolor <- ax$zerolinecolor %||% "#C9D1D8"
    ax$tickfont <- utils::modifyList(list(size = 11, color = "#6B7780"), ax$tickfont %||% list())
    p$x$layout[[e]] <- ax
  }
  p$x$layout$hoverlabel <- list(bgcolor = "#FFFFFF", bordercolor = "#E3E7EB",
                                font = list(color = "#141A1F", size = 12.5, family = p$x$layout$font$family))
  if (is.null(p$x$layout$bargap)) p$x$layout$bargap <- 0.28
  p$x$layout$paper_bgcolor <- "rgba(0,0,0,0)"; p$x$layout$plot_bgcolor <- "rgba(0,0,0,0)"
  p$x$data <- lapply(p$x$data, function(tr) {
    es_linea <- identical(tr$type, "scatter") && grepl("lines", tr$mode %||% "") && !isTRUE(tr$fill %in% c("toself"))
    if (es_linea && length(tr$x) > 3 && (inherits(tr$x, "Date") || is.character(tr$x) && all(grepl("^\\d{4}-\\d{2}", utils::head(tr$x, 3))))) {
      tr$mode <- sub("+markers", "", tr$mode, fixed = TRUE); if (!grepl("markers", tr$mode)) tr$marker <- NULL
      tr$line$shape <- "spline"; tr$line$smoothing <- 0.5
    }
    if (identical(tr$type, "bar")) tr$marker$line <- list(width = 0)
    tr
  })
  p
}

# Gráficos fijos: sin zoom ni arrastre (ratón, rueda, doble clic ni gesto táctil).
# Se aplica a todos los gráficos envolviendo renderPlotly.
sin_zoom <- function(p) {
  zoom <- isTRUE(p$x$permitir_zoom)
  p <- plotly::plotly_build(p)
  # Misma letra que el resto del dashboard
  p$x$layout$font$family <- "Inter, 'Helvetica Neue', Arial, sans-serif"
  p <- estilo_moderno(p)
  p <- titulo_jerarquico(p)
  ejes <- grep("^[xy]axis[0-9]*$", names(p$x$layout), value = TRUE)
  # Solo los gráficos que lo piden (la dispersión) permiten ampliar arrastrando; doble clic vuelve
  for (e in union(ejes, c("xaxis", "yaxis"))) p$x$layout[[e]]$fixedrange <- !zoom
  # En ordenador: rueda del ratón para ampliar y arrastrar para moverse; en el móvil,
  # recuadro con el dedo (la rueda no existe y el gesto de pellizcar no lo admite el gráfico)
  movil <- isTRUE(shiny::getDefaultReactiveDomain()$input$movil)
  # Ordenador: rueda para ampliar y arrastrar para moverse. Móvil: pellizcar con dos dedos
  # para ampliar (como una foto), arrastrar con uno para moverse y doble toque para volver
  p$x$layout$dragmode <- if (zoom) "pan" else FALSE
  p$x$config$scrollZoom <- zoom && !movil
  p$x$config$doubleClick <- if (zoom) "reset" else FALSE
  p$x$config$displayModeBar <- FALSE
  if (zoom && movil) p <- htmlwidgets::onRender(p, js_pellizco)
  # Áreas bajo las líneas en degradado (de color arriba a transparente abajo). La versión
  # de plotly.js de R no tiene relleno degradado: se marca la traza y se pinta en el navegador
  # El área va en una traza aparte (sin línea ni etiqueta). Se pasa el relleno a la línea con
  # los mismos datos y se quita esa traza: si no, la etiqueta emergente unificada muestra
  # un hueco con su color, sin nombre ni dato
  es_area <- function(tr) identical(tr$fill, "tozeroy") && isTRUE(tr$line$width == 0)
  quitar <- integer(0)
  for (k in seq_along(p$x$data)) {
    a <- p$x$data[[k]]; if (!es_area(a)) next
    for (j in seq_along(p$x$data)) {
      l <- p$x$data[[j]]
      if (j != k && !es_area(l) && is.null(l$fill) && identical(l$xaxis, a$xaxis) && identical(l$yaxis, a$yaxis) &&
          length(l$x) == length(a$x) && all(as.character(l$x) == as.character(a$x)) && isTRUE(all.equal(l$y, a$y))) {
        p$x$data[[j]]$fill <- "tozeroy"; p$x$data[[j]]$fillcolor <- a$fillcolor
        quitar <- c(quitar, k); break
      }
    }
  }
  if (length(quitar)) p$x$data <- p$x$data[-quitar]
  # Con varias áreas superpuestas, más suaves, para que no parezcan apiladas
  areas <- which(vapply(p$x$data, function(tr) identical(tr$fill, "tozeroy") && is.character(tr$fillcolor) &&
                                     grepl("^#[0-9A-Fa-f]{6}", tr$fillcolor), logical(1)))
  ejes_y <- vapply(p$x$data[areas], function(tr) tr$yaxis %||% "y", character(1))
  for (k in areas) {
    n <- sum(ejes_y == (p$x$data[[k]]$yaxis %||% "y"))
    p$x$data[[k]]$meta <- paste0(substr(p$x$data[[k]]$fillcolor, 1, 7), "|", if (n > 1) 0.16 else 0.30)
  }
  hay_area <- length(areas) > 0
  if (hay_area) p <- htmlwidgets::onRender(p, js_degradado)
  # Anotaciones: con una sola, plotly a veces envuelve cada campo en una lista sin nombre
  # (x = list(0)), y htmlwidgets da error al publicarlo. Se deja cada campo como valor simple.
  if (length(p$x$layout$annotations))
    p$x$layout$annotations <- lapply(p$x$layout$annotations, function(a) lapply(a, function(v)
      if (is.list(v) && length(v) == 1 && is.null(names(v)) || is.list(v) && length(v) == 1 && identical(names(v), "")) v[[1]] else v))
  avisar_hecho()
  p
}
# Zoom con dos dedos en el móvil (plotly.js no lo trae): amplía alrededor del punto medio
# entre los dedos, igual que en una foto
js_pellizco <- "
function(el) {
  el.style.touchAction = 'none';
  var ini = null, pendiente = null;
  function datos(e) {
    var a = e.touches[0], b = e.touches[1], caja = el.querySelector('.nsewdrag').getBoundingClientRect();
    return { d: Math.hypot(a.clientX - b.clientX, a.clientY - b.clientY),
             fx: ((a.clientX + b.clientX) / 2 - caja.left) / caja.width,
             fy: 1 - ((a.clientY + b.clientY) / 2 - caja.top) / caja.height };
  }
  el.addEventListener('touchstart', function(e) {
    if (e.touches.length !== 2) return;
    e.preventDefault(); e.stopPropagation();
    var f = datos(e), L = el._fullLayout;
    ini = { d: f.d, fx: f.fx, fy: f.fy, xr: L.xaxis.range.slice(), yr: L.yaxis.range.slice() };
  }, { capture: true, passive: false });
  el.addEventListener('touchmove', function(e) {
    if (!ini || e.touches.length !== 2) return;
    e.preventDefault(); e.stopPropagation();
    var f = datos(e), k = ini.d / Math.max(f.d, 1);
    function nuevo(r, frac) { var c = r[0] + frac * (r[1] - r[0]), w = (r[1] - r[0]) * k; return [c - frac * w, c + (1 - frac) * w]; }
    var upd = { 'xaxis.range': nuevo(ini.xr, ini.fx), 'yaxis.range': nuevo(ini.yr, ini.fy) };
    if (!pendiente) requestAnimationFrame(function() { Plotly.relayout(el, pendiente); pendiente = null; });
    pendiente = upd;
  }, { capture: true, passive: false });
  el.addEventListener('touchend', function(e) { if (e.touches.length < 2) ini = null; }, { capture: true });
}"
js_degradado <- "
function(el) {
  var pinta = function() {
    var svg = el.querySelector('svg.main-svg'); if (!svg) return;
    var defs = svg.querySelector('defs') || svg.insertBefore(document.createElementNS('http://www.w3.org/2000/svg', 'defs'), svg.firstChild);
    el.querySelectorAll('g.trace.scatter').forEach(function(g, i) {
      var d = g.__data__ && g.__data__[0] && g.__data__[0].trace; if (!d || !d.meta || d.fill !== 'tozeroy') return;
      var col = String(d.meta).split('|')[0], alfa = parseFloat(String(d.meta).split('|')[1]) || 0.3;
      var path = g.querySelector('path.js-fill'); if (!path) return;
      var ya = el._fullLayout[d.yaxis === 'y' ? 'yaxis' : 'yaxis' + d.yaxis.slice(1)]; if (!ya) return;
      var id = 'degr-' + el.id + '-' + i, gr = defs.querySelector('#' + id);
      if (!gr) {
        gr = document.createElementNS('http://www.w3.org/2000/svg', 'linearGradient'); gr.setAttribute('id', id);
        gr.setAttribute('gradientUnits', 'userSpaceOnUse'); gr.setAttribute('x1', 0); gr.setAttribute('x2', 0);
        [[0, alfa], [1, 0.01]].forEach(function(s) {
          var st = document.createElementNS('http://www.w3.org/2000/svg', 'stop');
          st.setAttribute('offset', s[0]); st.setAttribute('stop-color', col); st.setAttribute('stop-opacity', s[1]); gr.appendChild(st);
        });
        defs.appendChild(gr);
      }
      var top = 0; try { top = path.getBBox().y; } catch (e) {}
      gr.setAttribute('y1', top); gr.setAttribute('y2', ya._length);
      path.style.fill = 'url(#' + id + ')'; path.style.fillOpacity = 1;
    });
  };
  pinta(); el.on('plotly_afterplot', pinta);
}"
# Avisa al navegador de que un elemento ya está calculado, para que la barra de carga avance de
# verdad mientras el servidor prepara el resto (los valores llegan todos juntos al final)
avisar_hecho <- function() {
  dom <- shiny::getDefaultReactiveDomain()
  if (!is.null(dom)) try(dom$sendCustomMessage("grafico_hecho", list()), silent = TRUE)
  invisible(NULL)
}
renderUI <- function(expr, env = parent.frame(), quoted = FALSE, ...) {
  if (!quoted) expr <- substitute(expr)
  shiny::renderUI(bquote({ .r <- .(expr); avisar_hecho(); .r }), env = env, quoted = TRUE, ...)
}
renderValueBox <- function(expr, env = parent.frame(), quoted = FALSE) {
  if (!quoted) expr <- substitute(expr)
  shinydashboard::renderValueBox(bquote({ .r <- .(expr); avisar_hecho(); .r }), env = env, quoted = TRUE)
}
renderPlotly <- function(expr, env = parent.frame(), quoted = FALSE) {
  if (!quoted) expr <- substitute(expr)
  plotly::renderPlotly(bquote(sin_zoom(.(expr))), env = env, quoted = TRUE)
}

for (f in c("R/territorios.R", "R/secciones.R", "R/panel.R", "R/utils_app.R", "R/actualizacion.R", "R/informe_pdf.R")) source(f, encoding = "UTF-8")

ruta_panel <- Sys.getenv("PANEL_RDS", "data/panel.rds")
# Los datos los actualiza GitHub y Connect Cloud vuelve a publicar la app. Como
# respaldo, si la app ve que falta el último mes publicado (GitHub aún no ha pasado),
# lo descarga ella misma en segundo plano. Se desactiva con AUTOACTUALIZAR=no.
autoactualizar <- Sys.getenv("AUTOACTUALIZAR", "si") == "si"

# Sin ningún dato no hay nada que enseñar: la primera vez se descarga todo
# antes de arrancar (tarda unos minutos). Lo normal es subir data/panel.rds.
if (!file.exists(ruta_panel)) {
  message("No hay datos todavía. Descargando todo desde TGSS y SEPE (tarda unos minutos)…")
  tryCatch(actualizar_panel(ruta_panel),
           error = function(e) message("✖ No se pudo descargar: ", conditionMessage(e)))
  if (!file.exists(ruta_panel)) stop("No hay datos y la descarga ha fallado. Revisa los mensajes del log.")
}

# Con datos ya disponibles, la búsqueda de meses nuevos va en segundo plano. Se
# comprueba al arrancar, cada vez que alguien abre la app y cada 30 minutos mientras
# hay alguien conectado (si falta el mes esperado y no se ha intentado en la última media hora).
proceso_bg <- NULL
bg_resultado_mostrado <- FALSE
comprobar_actualizacion <- function() {
  if (!autoactualizar || (!is.null(proceso_bg) && proceso_bg$is_alive())) return(invisible(FALSE))
  p <- tryCatch(lanzar_actualizacion_bg(ruta_panel), error = function(e) { message("✖ ", conditionMessage(e)); NULL })
  if (!is.null(p)) { proceso_bg <<- p; bg_resultado_mostrado <<- FALSE }
  invisible(!is.null(p))
}
comprobar_actualizacion()

# Estado del proceso en segundo plano: "no", "en_curso" o "terminado"
estado_bg <- function() {
  if (is.null(proceso_bg)) return("no")
  if (proceso_bg$is_alive()) return("en_curso")
  if (!bg_resultado_mostrado) {
    bg_resultado_mostrado <<- TRUE
    if (file.exists("logs/actualizacion.log")) message(paste(readLines("logs/actualizacion.log", warn = FALSE), collapse = "\n"))
  }
  "terminado"
}

cargar_datos <- function() {
  mtime_cargado <<- if (file.exists(ruta_panel)) file.mtime(ruta_panel) else NA
  datos <<- readRDS(ruta_panel)
  panel <<- completar_panel(datos$panel)
  secciones <<- datos$secciones
  # Índices para no recorrer el panel entero (casi un millón de filas) en cada consulta
  indice    <<- split(seq_len(nrow(panel)), paste(panel$id, panel$indicador, sep = "|"))
  indice_id <<- split(seq_len(nrow(panel)), panel$id)
  indice_ind <<- split(seq_len(nrow(panel)), panel$indicador)
  indice_sec <<- if (!is.null(secciones)) split(seq_len(nrow(secciones)), secciones$id)
  invisible(datos)
}
#' Filas del panel de unos territorios y/o indicadores (por índice, sin recorrer todo)
px <- function(ids = NULL, inds = NULL) {
  filas <- if (is.null(inds)) unlist(indice_id[ids], use.names = FALSE)
    else if (is.null(ids)) unlist(indice_ind[inds], use.names = FALSE)
    else unlist(indice[as.vector(outer(ids, inds, paste, sep = "|"))], use.names = FALSE)
  panel[sort(filas), , drop = FALSE]
}
#' Filas de la tabla por sección de un territorio
sx <- function(id) secciones[indice_sec[[id]] %||% integer(0), , drop = FALSE]
# Indicadores derivados añadidos después de construir el panel: si el panel guardado aún no
# los trae (se generó con una versión anterior), se calculan aquí al cargarlo
completar_panel <- function(p) {
  if (!"peso_fijo_disc_afil" %in% p$indicador && all(c("afil_ctr_fijo_disc", "afil_rg_sin_se") %in% p$indicador)) {
    f <- p |> filter(indicador %in% c("afil_ctr_fijo_disc", "afil_rg_sin_se")) |> select(id, periodo, indicador, valor) |>
      tidyr::pivot_wider(names_from = indicador, values_from = valor) |>
      transmute(id, periodo, indicador = "peso_fijo_disc_afil", valor = 100 * afil_ctr_fijo_disc / afil_rg_sin_se) |>
      filter(is.finite(valor))
    p <- bind_rows(p, calcular_variaciones(f))
  }
  p
}
periodos_disponibles <- function() {
  p <- px("ES", c("afiliacion", "paro")) |>
    distinct(periodo) |>
    arrange(desc(periodo)) |>
    pull(periodo)
  setNames(as.character(p), mes_largo(p))
}

cargar_datos()
opciones_periodo <- periodos_disponibles()
opciones_ui <- opciones_periodo   # meses con los que se construye la interfaz

logo_informe <- if (file.exists("data/logo.rds")) readRDS("data/logo.rds") else NULL
hay_logo    <- file.exists("www/logo_ccoo.jpg")

# Acceso rápido a un dato concreto
dato <- function(id, ind, per) {
  r <- px(id, ind); r <- r[r$periodo == per, ]
  if (nrow(r)) r[1, ] else NULL
}

# Último dato disponible hasta un mes (para series que se publican más tarde)
dato_ult <- function(id, ind, per) {
  r <- px(id, ind); r <- r[r$periodo <= per, ]
  if (nrow(r)) r[which.max(r$periodo), ] else NULL
}

serie <- function(ids, inds, desde, hasta) {
  px(ids, inds) |> filter(periodo >= desde, periodo <= hasta)
}
geo <- if (file.exists("data/geo.rds")) readRDS("data/geo.rds") else NULL

# Contexto histórico de un indicador en el mes m: posición del nivel en la serie y
# comparación de la variación mensual con la del mismo mes de años anteriores.
# sentido = 1 si subir es bueno (afiliación) y -1 si es malo (paro).
contexto_historico <- function(t, ind, m, sentido, nombre) {
  s <- px(t, ind) |> filter(periodo <= m, !is.na(valor)) |> arrange(periodo)
  if (nrow(s) < 25 || max(s$periodo) != m) return(NULL)
  ord <- c("", "segundo ", "tercer ")
  partes <- character()
  # 1) Nivel frente a toda la serie
  actual <- s$valor[nrow(s)]
  if (sentido > 0) {
    k <- sum(s$valor > actual) + 1
    if (k == 1) partes <- c(partes, paste0("marca el máximo de la serie, iniciada en ", format(s$periodo[1], "%Y"), ","))
    else if (k <= 3) {
      mx <- s[which.max(s$valor), ]
      partes <- c(partes, paste0("es el ", ord[k], "nivel más alto de la serie, a ", fmt_num(mx$valor - actual),
                                 " del máximo de ", mes_largo(mx$periodo)))
    }
  } else {
    k <- sum(s$valor < actual) + 1
    if (k == 1) partes <- c(partes, paste0("marca el mínimo de la serie, iniciada en ", format(s$periodo[1], "%Y"), ","))
    else if (k <= 3) partes <- c(partes, paste0("es el ", ord[k], "nivel más bajo de la serie"))
  }
  # 2) Variación mensual frente al mismo mes de otros años
  mm <- s |> filter(format(periodo, "%m") == format(m, "%m"), !is.na(var_m_abs))
  if (nrow(mm) >= 4) {
    v <- mm$var_m_abs[nrow(mm)]; previos <- mm[-nrow(mm), ]
    mes_n <- tolower(format(m, "%B")); mes_n <- c("enero","febrero","marzo","abril","mayo","junio","julio","agosto",
                                                   "septiembre","octubre","noviembre","diciembre")[as.integer(format(m, "%m"))]
    desde <- format(mm$periodo[1], "%Y")
    bueno <- sentido * v
    k_mejor <- sum(sentido * previos$var_m_abs > bueno) + 1
    k_peor  <- sum(sentido * previos$var_m_abs < bueno) + 1
    media <- mean(previos$var_m_abs)
    frase <- if (k_peor <= 3) paste0("es el ", ord[k_peor], "peor ", mes_n, " desde ", desde)
             else if (k_mejor <= 3) paste0("es el ", ord[k_mejor], "mejor ", mes_n, " desde ", desde)
    # «El mayor aumento en un octubre desde 2020»: último año con una variación igual o mayor en el mismo sentido
    extremo <- if (v > 0) previos$periodo[previos$var_m_abs >= v] else previos$periodo[previos$var_m_abs <= v]
    if (length(extremo) && as.integer(format(max(extremo), "%Y")) <= as.integer(format(m, "%Y")) - 3)
      frase <- c(frase, paste0("registra la ", if (v > 0) "mayor subida" else "mayor bajada", " en un ", mes_n, " desde ",
                               format(max(extremo), "%Y")))
    partes <- c(partes, frase)
    media_txt <- paste0("La variación media de los meses de ", mes_n, " desde ", desde, " es de ",
                        fmt_signo(media, 0), " personas.")
  }
  txt <- if (length(partes)) paste0("En perspectiva, ", nombre, " ", sub(",$", "", paste(partes, collapse = " y ")), ".")
  if (exists("media_txt")) txt <- paste(c(txt, media_txt), collapse = " ")
  if (!length(txt) || !nzchar(txt)) NULL else txt
}

# Texto de la «Lectura del mes» (lo usan la app y el informe PDF)
frases_lectura <- function(t, cmp, m) {
  verbo <- function(x, sube, baja) if (is.na(x)) "" else if (x >= 0) sube else baja
  frases <- list()
  a <- dato(t, "afiliacion", m)
  if (!is.null(a)) {
    frases$afil <- paste0(
      "En ", mes_largo(m), ", la afiliación media a la Seguridad Social ", en_terr(t), " se sitúa en ",
      fmt_num(a$valor), " personas. ",
      if (!is.na(a$var_m_abs)) paste0("Respecto al mes anterior ", verbo(a$var_m_abs, "aumenta", "disminuye"),
                                       " en ", fmt_num(abs(a$var_m_abs)), " personas, un ", fmt_num(abs(a$var_m_pct), 1), " %. "),
      if (!is.na(a$var_a_abs)) paste0("En el último año ", verbo(a$var_a_abs, "crece", "cae"), " en ",
                                       fmt_num(abs(a$var_a_abs)), " personas, un ", fmt_num(abs(a$var_a_pct), 1), " %."))
  }
  frases$afil_ctx <- contexto_historico(t, "afiliacion", m, 1, "la afiliación de este mes")
  pa <- dato(t, "paro", m)
  if (!is.null(pa)) {
    pm <- dato(t, "peso_mujeres_paro", m); pe <- dato(t, "peso_extranjeros_paro", m)
    frases$paro <- paste0(
      "El paro registrado alcanza a ", fmt_num(pa$valor), " personas. ",
      if (!is.na(pa$var_m_abs)) paste0("En el mes ", verbo(pa$var_m_abs, "sube", "baja"), " en ",
                                        fmt_num(abs(pa$var_m_abs)), " personas, un ", fmt_num(abs(pa$var_m_pct), 1), " %. "),
      if (!is.na(pa$var_a_abs)) paste0("En el último año ", verbo(pa$var_a_abs, "sube", "baja"), " en ",
                                        fmt_num(abs(pa$var_a_abs)), " personas, un ", fmt_num(abs(pa$var_a_pct), 1), " %. "),
      if (!is.null(pm)) paste0("Las mujeres son el ", fmt_num(pm$valor, 1), " % de la población en paro"),
      if (!is.null(pm) && !is.null(pe)) paste0(" y las personas extranjeras, el ", fmt_num(pe$valor, 1), " %."),
      if (!is.null(pm) && is.null(pe)) ".")
  }
  frases$paro_ctx <- contexto_historico(t, "paro", m, -1, "el paro de este mes")
  ae <- dato_ult(t, "afil_extranjera", m); pe_a <- if (!is.null(ae)) dato(t, "peso_extranjeros_afil", ae$periodo)
  if (!is.null(ae) && !is.na(ae$var_a_abs)) {
    frases$ext <- paste0(
      "La afiliación de personas extranjeras", if (ae$periodo < m) paste0(" (último dato, ", mes_largo(ae$periodo), ")"),
      " es de ", fmt_num(ae$valor), " personas, ", fmt_num(abs(ae$var_a_abs)), " ",
      verbo(ae$var_a_abs, "más", "menos"), " que hace un año, un ", fmt_num(abs(ae$var_a_pct), 1), " %",
      if (!is.null(pe_a)) paste0(". Supone el ", fmt_num(pe_a$valor, 1), " % de la afiliación total"), ".")
  }
  ct <- dato(t, "contratos", m); tm <- dato(t, "temporalidad", m)
  if (!is.null(ct) && !is.null(tm)) {
    frases$contratos <- paste0("Se registran ", fmt_num(ct$valor), " contratos, de los que el ",
                               fmt_num(tm$valor, 1), " % son temporales.")
  }
  if (cmp != t) {
    ac <- dato(cmp, "afiliacion", m); pc <- dato(cmp, "paro", m)
    if (!is.null(ac) && !is.null(pc) && !is.null(a) && !is.null(pa) &&
        !anyNA(c(a$var_a_pct, ac$var_a_pct, pa$var_a_pct, pc$var_a_pct))) {
      ev_a <- if (a$var_a_pct >= ac$var_a_pct) "mejor" else "peor"
      ev_p <- if (pa$var_a_pct <= pc$var_a_pct) "mejor" else "peor"
      frases$comp <- paste0(
        "Como referencia, ", en_terr(cmp), " la afiliación varía un ", fmt_signo(ac$var_a_pct, 1, " %"),
        " interanual y el paro un ", fmt_signo(pc$var_a_pct, 1, " %"), ". ",
        if (ev_a == ev_p) paste0("Por tanto, ", en_terr(t), " tanto la afiliación como el paro evolucionan ", ev_a,
                                 " que ", en_terr(cmp), ".")
        else paste0("Por tanto, ", en_terr(t), " la afiliación evoluciona ", ev_a, " que ", en_terr(cmp),
                    ", mientras que el paro evoluciona ", ev_p, "."))
    }
  }
  if (!length(frases)) return("Sin datos para este mes y territorio.")
  unlist(frases)
}

# «Lectura del mes» del Resumen: en qué sentido se mueven afiliación y paro, si es lo normal
# en ese mes, qué sectores y colectivos lo explican y, cuando van en el mismo sentido, qué
# indicios dan los datos. Solo afirma lo que se ve en los datos; lo general va como «suele».
estacion_mes <- c(
  "En enero pesan el final de la campaña de Navidad y de los contratos de diciembre.",
  "En febrero pesa la recuperación tras la caída de enero.",
  "En marzo pesa el arranque de la temporada de primavera en hostelería, agricultura y construcción.",
  "En abril pesan la Semana Santa (según el año, en marzo o en abril) y el inicio de la temporada en hostelería.",
  "En mayo pesan las campañas de primavera y la preparación del verano.",
  "En junio pesan el inicio del verano en hostelería y el fin del curso escolar, que en educación se nota sobre todo a final de mes.",
  "En julio pesan el verano en hostelería y el fin del curso escolar en educación.",
  "En agosto pesan el verano en hostelería y la parada de la actividad en industria y educación.",
  "En septiembre pesan el inicio del curso escolar y la vendimia, frente al final de la temporada turística.",
  "En octubre pesan el final de las campañas agrarias y de la temporada turística, frente a la consolidación del curso escolar.",
  "En noviembre pesan el final de las campañas agrarias de otoño y de la temporada turística.",
  "En diciembre pesa la campaña de Navidad en comercio, hostelería y logística.")

# Hitos del mes y titular. Reglas fijas sobre los datos; cada hito dice desde cuándo hay serie.
# prio: 1 récord en colectivos / cambio de tendencia, 2 mejor o peor mes de su tipo, 3 resto.
# val: +1 favorable, −1 desfavorable (para el color y para unir el titular con «y» o «pero»).
hitos_mes <- function(t, m) {
  mes_i <- as.integer(format(m, "%m")); mes_n <- meses_largo[mes_i]; anio <- as.integer(format(m, "%Y"))
  serie <- function(ind) { r <- px(t, ind); r <- r[r$periodo <= m & !is.na(r$valor), ]
    r[order(r$periodo), ] }
  hs <- list(); add <- function(...) hs[[length(hs) + 1]] <<- list(...)
  inds <- list(
    list(ind = "afiliacion", nom = "la afiliación", chip = "Afiliación", sube_bien = TRUE, total = TRUE),
    list(ind = "paro", nom = "el paro", chip = "Paro", sube_bien = FALSE, total = TRUE),
    list(ind = "paro_mujeres", nom = "el paro de las mujeres", chip = "Paro de mujeres", sube_bien = FALSE, total = FALSE),
    list(ind = "paro_menores25", nom = "el paro de menores de 25 años", chip = "Paro de menores de 25 años", sube_bien = FALSE, total = FALSE),
    list(ind = "afil_mujeres", nom = "la afiliación de mujeres", chip = "Afiliación de mujeres", sube_bien = TRUE, total = FALSE),
    list(ind = "afil_extranjera", nom = "la afiliación extranjera", chip = "Afiliación extranjera", sube_bien = TRUE, total = FALSE),
    list(ind = "afil_menores25", nom = "la afiliación de menores de 25 años", chip = "Afiliación de menores de 25 años", sube_bien = TRUE, total = FALSE)
    # (55 años y más no: con el envejecimiento, su máximo histórico se repite casi cada mes)
  )
  for (k in inds) {
    r <- serie(k$ind); if (!nrow(r) || max(r$periodo) != m) next
    v <- r$valor[nrow(r)]; ant <- r[-nrow(r), ]; desde <- format(min(r$periodo), "%Y")
    if (as.numeric(m - min(r$periodo)) < 5 * 365) next
    bien <- function(x) if (k$sube_bien) x else -x
    # Récord de toda la serie
    rec <- FALSE
    if (nrow(ant) && v > max(ant$valor)) { rec <- TRUE; add(ind = k$ind, tipo = "nivel", prio = if (k$total) 2 else 1, val = bien(1),
      frase = paste0(k$nom, " marca el máximo de la serie (desde ", desde, ")"), chip = paste0(k$chip, ": máximo de la serie (desde ", desde, ")")) }
    if (nrow(ant) && v < min(ant$valor)) { rec <- TRUE; add(ind = k$ind, tipo = "nivel", prio = if (k$total) 2 else 1, val = bien(-1),
      frase = paste0(k$nom, " marca el mínimo de la serie (desde ", desde, ")"), chip = paste0(k$chip, ": mínimo de la serie (desde ", desde, ")")) }
    if (!k$total) next
    # Mejor o peor mes de su tipo
    mm <- ant[as.integer(format(ant$periodo, "%m")) == mes_i, ]
    if (nrow(mm) >= 4 && !rec) {
      mejor <- if (k$sube_bien) v > mm$valor else v < mm$valor
      tipo <- function(buen) if (buen) (if (k$sube_bien) "mejor" else "menor") else (if (k$sube_bien) "peor" else "mayor")
      for (buen in c(TRUE, FALSE)) {
        supera <- if (buen) mejor else !mejor
        if (all(supera)) add(ind = k$ind, tipo = "nivel", prio = 3, val = if (buen) 1 else -1,
          frase = if (k$sube_bien) paste0(k$nom, " marca el ", tipo(buen), " ", mes_n, " de la serie (desde ", desde, ")")
                  else paste0(k$nom, " marca el ", tipo(buen), " nivel en un ", mes_n, " de la serie (desde ", desde, ")"),
          chip = paste0(k$chip, ": ", if (k$sube_bien) paste(tipo(buen), mes_n) else paste(tipo(buen), "nivel en un", mes_n),
                        " de la serie (desde ", desde, ")"))
        else {
          ult <- max(as.integer(format(mm$periodo[!supera], "%Y")))
          if (anio - ult >= 5) add(ind = k$ind, tipo = "nivel", prio = 3, val = if (buen) 1 else -1,
            frase = if (k$sube_bien) paste0(k$nom, " marca el ", tipo(buen), " ", mes_n, " desde ", ult)
                    else paste0(k$nom, " marca su ", tipo(buen), " nivel en un ", mes_n, " desde ", ult),
            chip = paste0(k$chip, ": ", if (k$sube_bien) paste(tipo(buen), mes_n) else paste(tipo(buen), "nivel en un", mes_n),
                          " desde ", ult))
        }
      }
    }
    # Variación mensual fuera de lo común para ese mes
    # En %: en cifras absolutas, una serie que crece daría «la mayor caída» solo por su tamaño
    vm <- r$var_m_pct[nrow(r)]; vh <- mm$var_m_pct[!is.na(mm$var_m_pct)]; anios <- as.integer(format(mm$periodo[!is.na(mm$var_m_pct)], "%Y"))
    if (!is.na(vm) && length(vh) >= 4 && vm != 0) {
      mas <- if (vm > 0) vh >= vm else vh <= vm       # años con una variación igual o más extrema en el mismo sentido
      palabra <- paste0(if (vm > 0) "mayor subida" else "mayor caída")
      if (!any(mas) || anio - max(anios[mas]) >= 5) {
        cuando <- if (!any(mas)) paste0("de la serie (desde ", desde, ")") else paste("desde", max(anios[mas]))
        add(ind = k$ind, tipo = "variacion", prio = 2, val = bien(sign(vm)),
            frase = paste0(k$nom, " registra la ", palabra, " en un ", mes_n, " ", cuando),
            chip = paste0(k$chip, ": ", palabra, " en un ", mes_n, " ", cuando))
      }
    }
    # Cambio de tendencia interanual
    va <- r$var_a_abs; va <- va[!is.na(va)]
    if (length(va) >= 8) {
      s0 <- sign(va[length(va)]); prev <- rev(va[-length(va)]); n <- 0
      while (n < length(prev) && sign(prev[n + 1]) == -s0 && s0 != 0) n <- n + 1
      if (n >= 6) {
        txt <- paste0("primer ", if (s0 > 0) "aumento" else "descenso", " interanual tras ", n, " meses de ", if (s0 > 0) "caídas" else "subidas")
        add(ind = k$ind, tipo = "tendencia", prio = 1, val = bien(s0), frase = paste(k$nom, "registra su", txt), chip = paste0(k$chip, ": ", txt))
      }
    }
  }
  hs
}

# Cómo va un indicador frente a lo habitual en ese mes (para el titular cuando no hay hito)
frente_habitual <- function(t, m, ind, nom, sube_bien, umbral) {
  r <- dato(t, ind, m); if (is.null(r) || is.na(r$var_m_pct)) return(NULL)
  mes_i <- as.integer(format(m, "%m"))
  h <- px(t, ind); h <- h[h$periodo < m & format(h$periodo, "%Y") != "2020" &
                          as.integer(format(h$periodo, "%m")) == mes_i & !is.na(h$var_m_pct), ]
  if (nrow(h) < 3) return(NULL)
  dif <- r$var_m_pct - stats::median(h$var_m_pct); x <- r$var_m_pct
  verbo <- if (x >= 0) (if (sube_bien) "crece" else "sube") else (if (sube_bien) "cae" else "baja")
  if (abs(dif) < umbral) return(list(val = 0, frase = paste(nom, verbo, "como es habitual")))
  mas <- (dif > 0) == (x >= 0)   # se mueve más que lo habitual en su propio sentido
  list(val = if ((dif > 0) == sube_bien) 1 else -1, frase = paste(nom, verbo, if (mas) "más" else "menos", "de lo habitual"))
}

titular_mes <- function(t, m, hs) {
  # Para cada indicador: cambio de tendencia > variación fuera de lo común > frente a lo habitual;
  # el nivel (récords, mejor mes) solo si el mes se comporta como es habitual: en una serie que
  # crece, «mejor noviembre de la serie» se repite casi todos los años y no es noticia
  elige <- function(ind, nom, sube_bien, umbral) {
    de <- function(tp) { h <- Filter(function(x) x$ind == ind && x$tipo == tp, hs); if (length(h)) h[[1]] }
    fh <- frente_habitual(t, m, ind, nom, sube_bien, umbral)
    de("tendencia") %||% de("variacion") %||% (if (!is.null(fh) && fh$val == 0) de("nivel")) %||% fh
  }
  ha <- elige("afiliacion", "la afiliación", TRUE, 0.15)
  hp <- elige("paro", "el paro", FALSE, 0.6)
  partes <- Filter(Negate(is.null), list(ha, hp))
  if (!length(partes)) return(NULL)
  if (length(partes) == 2 && is.null(ha$tipo) && is.null(hp$tipo) && ha$val == 0 && hp$val == 0)
    txt <- paste("Afiliación y paro se mueven como es habitual en", meses_largo[as.integer(format(m, "%m"))])
  else if (length(partes) == 2) {
    # Primero lo más llamativo (un hito antes que la comparación con lo habitual)
    if (is.null(ha$tipo) && !is.null(hp$tipo)) partes <- rev(partes)
    une <- if (partes[[1]]$val * partes[[2]]$val < 0) ", pero " else " y "
    f2 <- partes[[2]]$frase
    # Sin repetir «registra la mayor … en un noviembre»: «…, pero el paro, la mayor subida desde 2020»
    if (identical(partes[[1]]$tipo, "variacion") && identical(partes[[2]]$tipo, "variacion"))
      f2 <- sub(paste0(" en un ", meses_largo[as.integer(format(m, "%m"))]), "", sub(" registra la ", ", la ", f2))
    txt <- paste0(partes[[1]]$frase, une, f2)
  } else txt <- partes[[1]]$frase
  usados <- vapply(partes, function(x) x$frase, "")
  list(titular = paste0(toupper(substr(txt, 1, 1)), substr(txt, 2, nchar(txt))), usados = usados)
}

lectura_mes <- function(t, m) {
  a <- dato(t, "afiliacion", m); pa <- dato(t, "paro", m)
  if (is.null(a) || is.null(pa) || is.na(a$var_m_abs) || is.na(pa$var_m_abs))
    return(list(titulo = NULL, bloques = list(list(et = NULL, txt = "Sin datos de afiliación y paro para este mes y territorio."))))
  vm <- function(ind) { r <- dato(t, ind, m); if (is.null(r) || is.na(r$var_m_abs)) NA_real_ else r$var_m_abs }
  estable <- function(x) abs(x) < 0.1
  sa <- if (estable(a$var_m_pct)) 0 else sign(a$var_m_abs)
  sp <- if (estable(pa$var_m_pct)) 0 else sign(pa$var_m_abs)
  mov <- function(r, sube, baja) {
    if (estable(r$var_m_pct)) return(paste0("se mantiene prácticamente estable (", fmt_signo(r$var_m_abs), " personas)"))
    paste0(if (r$var_m_abs > 0) sube else baja, " en ", fmt_num(abs(r$var_m_abs)), " personas, un ",
           fmt_num(abs(r$var_m_pct), 1), "\u00a0%")
  }
  titulo <- paste0(c("Menos empleo", "Empleo estable", "Más empleo")[sa + 2], " y ",
                   c("menos paro", "paro estable", "más paro")[sp + 2])
  mismo <- sa != 0 && sa == sp
  bloques <- list()
  bloques$que <- list(et = "Qué ha pasado", txt = paste0(
    "En ", mes_largo(m), ", ", en_terr(t), ", la afiliación media ", mov(a, "aumenta", "disminuye"),
    ", y el paro registrado ", mov(pa, "sube", "baja"), "."))

  # ── Estacionalidad: comparación con el mismo mes de años anteriores (sin 2020)
  mes_i <- as.integer(format(m, "%m")); mes_n <- meses_largo[mes_i]
  mes_pl <- paste0(mes_n, if (grepl("[aeiou]$", mes_n)) "s" else "es")
  hist <- function(ind) {
    r <- px(t, ind); r <- r[r$periodo < m & format(r$periodo, "%Y") != "2020" &
                            as.integer(format(r$periodo, "%m")) == mes_i & !is.na(r$var_m_pct), ]
    if (nrow(r) < 3) NULL else list(med = stats::median(r$var_m_pct), n = nrow(r), desde = format(min(r$periodo), "%Y"))
  }
  ha <- hist("afiliacion"); hp <- hist("paro")
  comp_h <- function(h, r, nombre, umbral, mejor_si_sube) {
    if (is.null(h)) return(NULL)
    suele <- if (abs(h$med) < 0.1) "suele mantenerse estable" else paste0("suele ", if (h$med > 0) "subir" else "bajar",
                                                                       " (mediana: ", fmt_signo(h$med, 1, "\u00a0%"), ")")
    dif <- r$var_m_pct - h$med
    val <- if (abs(dif) < umbral) "en línea con lo habitual"
      else if ((dif > 0) == mejor_si_sube) "mejor de lo habitual" else "peor de lo habitual"
    paste0(nombre, " ", suele, " y este año va ", val, " (", fmt_signo(round(r$var_m_pct, 1), 1, "\u00a0%"), ")")
  }
  partes <- c(comp_h(ha, a, "la afiliación", 0.15, TRUE), comp_h(hp, pa, "el paro", 0.6, FALSE))
  if (length(partes)) {
    bloques$estac <- list(et = paste0("¿Es lo normal en ", mes_n, "?"), txt = c(
      paste0("En los ", mes_pl, " desde ", (ha %||% hp)$desde, " (sin contar 2020), ", paste(partes, collapse = "; "), "."),
      estacion_mes[mes_i]))
  }

  # ── Sectores (no se compara entre CNAE distintas)
  misma_cnae <- cnae_de(m) == cnae_de(m %m-% months(1))
  txt_sec <- character(0); div_sect <- FALSE
  if (misma_cnae && !is.null(secciones)) {
    ag <- function(p) { x <- sx(t); x <- x[x$periodo == p, ]
      if (!nrow(x)) NULL else tapply(x$total, x$seccion, sum, na.rm = TRUE) }
    s1 <- ag(m); s0 <- ag(m %m-% months(1))
    if (!is.null(s1) && !is.null(s0)) {
      com <- intersect(names(s1), names(s0)); d <- s1[com] - s0[com]
      et <- etiquetas_secciones[etiquetas_secciones$cnae == cnae_de(m), ]
      nom <- function(k) sub("; ", " y ", tolower(et$etiqueta_seccion[match(k, et$seccion)]), fixed = TRUE)
      lista <- function(v) paste(paste0(nom(names(v)), " (", fmt_signo(v), ")"), collapse = ", ")
      umbral <- max(30, 0.08 * abs(a$var_m_abs))
      sube <- sort(d[d >= umbral], decreasing = TRUE)[seq_len(min(3, sum(d >= umbral)))]
      baja <- sort(d[d <= -umbral])[seq_len(min(3, sum(d <= -umbral)))]
      if (length(sube) || length(baja))
        txt_sec <- c(txt_sec, paste0("En afiliación, ",
          paste(c(if (length(sube)) paste0("ganan sobre todo ", lista(sube)), if (length(baja)) paste0("pierden sobre todo ", lista(baja))),
                collapse = "; "), "."))
      div_sect <- length(sube) > 0 && length(baja) > 0
    }
  }
  if (misma_cnae) {
    ps <- c("agricultura" = vm("paro_agricultura"), "industria" = vm("paro_industria"), "construcción" = vm("paro_construccion"),
            "servicios" = vm("paro_servicios"), "sin empleo anterior" = vm("paro_sin_empleo"))
    ps <- ps[!is.na(ps)]
    if (length(ps)) {
      # Lo que más pesa en el sentido del total y, si es relevante, lo que va al revés
      tp_ <- sum(ps); sube_p <- tp_ >= 0
      p_mis <- ps[if (sube_p) ps > 0 else ps < 0]; p_mis <- p_mis[order(-abs(p_mis))][seq_len(min(2, length(p_mis)))]
      p_con <- ps[if (sube_p) ps < 0 else ps > 0]; p_con <- p_con[abs(p_con) >= max(30, 0.15 * abs(tp_))]
      nomp <- function(k) ifelse(k == "sin empleo anterior", "entre quienes no tenían empleo anterior", paste0("en ", k))
      lst <- function(v) paste(paste0(nomp(names(v)), " (", fmt_signo(v), ")"), collapse = " y ")
      if (length(p_mis))
        txt_sec <- c(txt_sec, paste0("En el paro, por sector de la última actividad, ", if (sube_p) "sube" else "baja",
                                     " sobre todo ", lst(p_mis),
                                     if (length(p_con)) paste0("; en cambio, ", if (sube_p) "baja" else "sube", " ", lst(p_con)), "."))
    }
  } else {
    txt_sec <- "Es el primer mes con la CNAE-2025: no se compara por sectores con el mes anterior, que usa la CNAE-2009."
  }
  fd <- vm("afil_ctr_fijo_disc"); se <- vm("afil_general") - vm("afil_rg_sin_se")
  extra <- c(if (!is.na(se) && abs(se) >= max(50, 0.2 * abs(a$var_m_abs)))
               paste0("los sistemas especiales del Régimen General (agrario y hogar) ", if (se > 0) "suman " else "restan ",
                      fmt_num(abs(se)), " afiliaciones"),
             if (!is.na(fd) && abs(fd) >= max(50, 0.1 * abs(a$var_m_abs)))
               paste0("la afiliación con contrato fijo discontinuo ", if (fd > 0) "crece en " else "cae en ", fmt_num(abs(fd))))
  # S.E. Agrario: quien pasa a inactivo sigue afiliado (y cuenta en el total) aunque no trabaje
  sea_i <- vm("afil_sea_inactivos")
  if (!is.na(sea_i) && abs(sea_i) >= max(200, 0.2 * abs(a$var_m_abs)))
    extra <- c(extra, paste0("las personas inactivas del Sistema Especial Agrario (afiliadas entre campañas, sin trabajar) ",
                             if (sea_i > 0) "aumentan en " else "disminuyen en ", fmt_num(abs(sea_i))))
  if (length(extra)) txt_sec <- c(txt_sec, paste0("Además, ", if (length(extra) > 1)
    paste0(paste(extra[-length(extra)], collapse = ", "), " y ", extra[length(extra)]) else extra, "."))
  if (length(txt_sec)) bloques$sect <- list(et = "Por sectores", txt = txt_sec)

  # ── Colectivos: quién explica el movimiento, en relación con su peso
  # Para cada par de grupos que suman el total: si van en sentidos opuestos se dice;
  # si van en el mismo, se señala el grupo que pesa en la variación bastante más (≥10 pp)
  # que en el total. Si todo es proporcional, una sola frase.
  pct <- function(x) paste0(fmt_num(100 * x, 0), " %")
  # n: nombre del grupo; pl: TRUE si es plural (para concordar el verbo)
  # prep: "entre " (sube entre las mujeres…) o "" (crece la jornada parcial…, frase con su propio sujeto);
  # pref: contexto delante de la frase (p. ej. "en el Régimen General, ")
  colectivo <- function(i1, n1, pl1, i2, n2, pl2, sube, baja, que, del, prep = "entre ", pref = "") {
    v1 <- vm(i1); v2 <- vm(i2)
    if (is.na(v1) || is.na(v2)) return(NULL)
    s1 <- dato(t, i1, m)$valor; s2 <- dato(t, i2, m)$valor
    tot <- v1 + v2; if (abs(tot) < 1) return(NULL)
    verbo <- function(v) if (v >= 0) sube else baja
    mov <- if (tot > 0) "subida" else "bajada"
    if (sign(v1) != sign(v2) && v1 != 0 && v2 != 0) {
      if (min(abs(v1), abs(v2)) >= 0.15 * max(abs(v1), abs(v2)))
        return(list(tipo = "opuesto", suj = !nzchar(prep) || nzchar(pref),
                    txt = paste0(pref, verbo(v1), " ", prep, n1, " (", fmt_signo(v1), ") y ", verbo(v2),
                                 " ", prep, n2, " (", fmt_signo(v2), ")")))
      dom <- if (abs(v1) > abs(v2)) n1 else n2
      return(list(tipo = "desp", txt = paste0(pref, "la ", mov, " se concentra en ", dom)))
    }
    c1 <- v1 / tot; w1 <- s1 / (s1 + s2)
    if (abs(c1 - w1) < 0.10) return(list(tipo = "prop", que = que))
    g <- if (c1 > w1) list(n = n1, pl = pl1, c = c1, w = w1) else list(n = n2, pl = pl2, c = 1 - c1, w = 1 - w1)
    list(tipo = "desp", txt = paste0(pref, g$n, " ", if (g$pl) "suponen" else "supone", " el ", pct(g$c), " de la ", mov,
                                     ", aunque ", if (g$pl) "son" else "es", " el ", pct(g$w), " ", del))
  }
  frases_col <- function(nombre, sujeto, lista) {
    lista <- Filter(Negate(is.null), lista); if (!length(lista)) return(NULL)
    no_prop <- Filter(function(x) x$tipo != "prop", lista)
    tx <- vapply(seq_along(no_prop), function(k) {
      x <- no_prop[[k]]
      # Tras la primera frase, las de «sube entre… y baja entre…» necesitan el sujeto
      if (k > 1 && x$tipo == "opuesto" && !isTRUE(x$suj) && nzchar(sujeto)) paste(sujeto, x$txt) else x$txt }, "")
    props <- vapply(Filter(function(x) x$tipo == "prop", lista), `[[`, "", "que")
    may <- function(x) paste0(toupper(substr(x, 1, 1)), substr(x, 2, nchar(x)))
    # Si la primera frase ya trae su propio contexto («en el Régimen General, …»), no se antepone el nombre
    primera <- if (length(tx) && grepl("^en el ", tx[1])) may(tx[1]) else if (length(tx)) paste0(may(nombre), ", ", tx[1])
    out <- if (length(tx)) paste0(primera, ".", if (length(tx) > 1) paste0(" ", may(tx[-1]), ".", collapse = ""))
    # Siempre se dice de qué se habla («En el paro, por edad, …»), para que no se confunda con la frase anterior
    if (length(props)) out <- paste0(out, if (length(out)) " ", may(nombre), ", por ", paste(props, collapse = " y por "),
                                     ", la variación se reparte en proporción al peso de cada grupo.")
    out
  }
  fp <- frases_col("en el paro", "el paro", list(
    colectivo("paro_mujeres", "las mujeres", TRUE, "paro_hombres", "los hombres", TRUE, "sube", "baja", "sexo", "del paro"),
    colectivo("paro_menores25", "las personas menores de 25 años", TRUE, "paro_25ymas", "las personas de 25 años y más", TRUE, "sube", "baja", "edad", "del paro"),
    colectivo("paro_extranjeros", "la población extranjera", FALSE, "paro_espanoles", "la española", FALSE, "sube", "baja", "nacionalidad", "del paro")))
  # Afiliación extranjera frente al resto (solo si ya está publicada para este mes)
  ae <- dato(t, "afil_extranjera", m)
  col_ext <- NULL
  if (!is.null(ae) && !is.na(ae$var_m_abs)) {
    resto_v <- a$var_m_abs - ae$var_m_abs; resto_s <- a$valor - ae$valor
    if (sign(ae$var_m_abs) != sign(resto_v) && ae$var_m_abs != 0)
      col_ext <- list(tipo = "opuesto", suj = TRUE, txt = paste0(if (ae$var_m_abs > 0) "crece" else "cae", " la afiliación extranjera (",
                                                      fmt_signo(ae$var_m_abs), ") y ", if (resto_v > 0) "crece" else "cae",
                                                      " la del resto (", fmt_signo(resto_v), ")"))
    else if (abs(a$var_m_abs) >= 1) {
      c1 <- ae$var_m_abs / a$var_m_abs; w1 <- ae$valor / a$valor
      col_ext <- if (abs(c1 - w1) < 0.10) list(tipo = "prop", que = "nacionalidad")
        else list(tipo = "desp", txt = paste0("la población extranjera supone el ", pct(c1), " de la ",
                                              if (a$var_m_abs > 0) "subida" else "bajada", ", aunque es el ", pct(w1), " de la afiliación"))
    }
  }
  fa <- frases_col("en la afiliación", "la afiliación", list(
    colectivo("afil_mujeres", "las mujeres", TRUE, "afil_hombres", "los hombres", TRUE, "crece", "cae", "sexo", "de la afiliación"),
    colectivo("afil_menores25", "las personas menores de 25 años", TRUE, "afil_25ymas", "las personas de 25 años y más", TRUE,
              "crece", "cae", "edad", "de la afiliación"),
    col_ext,
    colectivo("afil_rg_parcial", "la jornada parcial", FALSE, "afil_rg_completa", "la completa", FALSE,
              "crece", "cae", "jornada", "del empleo con jornada", prep = "", pref = "en el Régimen General, ")))
  if (length(c(fp, fa))) bloques$col <- list(et = "Por colectivos", txt = c(fa, fp))

  # ── Por qué pueden ir en el mismo sentido (indicios en los datos)
  if (mismo) {
    ind <- character(0)
    if (sa > 0) {
      sinant <- vm("paro_sin_empleo"); men <- vm("paro_menores25")
      if (!is.na(sinant) && sinant > 0 && sinant >= 0.2 * pa$var_m_abs)
        ind <- c(ind, paste0("Una parte importante de la subida del paro es de personas sin empleo anterior (",
                             fmt_signo(sinant), "): gente que se incorpora a buscar trabajo, no que lo pierde."))
      else if (!is.na(men) && men > 0 && men >= 0.3 * pa$var_m_abs)
        ind <- c(ind, paste0("La subida del paro se concentra en menores de 25 años (", fmt_signo(men),
                             "), lo que apunta a incorporaciones al mercado de trabajo."))
      if (div_sect) ind <- c(ind, "Unos sectores contratan mientras otros pierden empleo: el saldo total de afiliación es positivo, pero quienes salen de los sectores que caen pasan al paro.")
      ind <- c(ind, "Los empleos nuevos no tienen por qué ocuparlos personas inscritas en el paro: pueden ser de otros territorios, personas que suman un segundo empleo o que no estaban inscritas.")
    } else {
      if (!is.na(fd) && fd < 0 && abs(fd) >= 0.15 * abs(a$var_m_abs))
        ind <- c(ind, paste0(if (abs(fd) >= abs(a$var_m_abs)) paste0("La afiliación con contrato fijo discontinuo cae en ", fmt_num(abs(fd)),
                                                           ", incluso más que el total. ")
                             else paste0("Parte de la caída de la afiliación es de fijos discontinuos (", fmt_signo(fd), "). "),
                             "Cuando los fijos discontinuos pasan a inactividad dejan de cotizar, pero no cuentan como paro registrado: ",
                             "el SEPE los clasifica como demandantes con relación laboral."))
      if (!is.na(se) && se < 0 && abs(se) >= 0.3 * abs(a$var_m_abs))
        ind <- c(ind, paste0("Buena parte de la caída está en los sistemas especiales, sobre todo el agrario (", fmt_signo(se), "). ",
                             "El fin de una campaña agraria no siempre se traslada al paro del territorio: parte de quienes trabajan en ella ",
                             "son de otros lugares o no se inscriben."))
      ind <- c(ind, "El paro también baja por motivos distintos de encontrar empleo: jubilaciones, paso a formación o abandono de la búsqueda.")
    }
    ind <- c(ind, paste0("Y no miden lo mismo: la afiliación cuenta empleos (media del mes, por centro de trabajo, ",
                         "y una persona con dos empleos cuenta dos veces), y el paro cuenta personas inscritas el último día del mes, ",
                         "por lugar de residencia. Un cambio a final de mes pesa más en el paro que en la media de afiliación."))
    bloques$porque <- list(et = paste0("¿Por qué ", if (sa > 0) "suben" else "bajan", " las dos a la vez?"), txt = ind)
  } else if (sa != 0 && sp != 0) {
    bloques$porque <- list(et = NULL, txt = if (sa < 0)
      "Es el patrón típico de la destrucción de empleo: quienes pierden el trabajo se inscriben en el paro."
      else "Es el patrón típico de la creación de empleo: parte de los nuevos empleos los ocupan personas que estaban inscritas.")
  }
  hs <- hitos_mes(t, m); tt <- titular_mes(t, m, hs)
  hs <- Filter(function(h) !(h$frase %in% tt$usados), hs)
  hs <- hs[order(vapply(hs, `[[`, 0, "prio"))][seq_len(min(4, length(hs)))]
  list(titulo = tt$titular %||% titulo, hitos = hs, bloques = unname(bloques), b = bloques,
       a = a, pa = pa, mismo = mismo)
}

# Posición del territorio frente a los de su nivel y frente a España
comparacion_territorial <- function(t, m) {
  if (t == "ES") return(NULL)
  pares <- if (startsWith(t, "PR")) {
    ps <- provincias_de(ccaa_de(t)); if (length(ps) > 2) list(ids = ps, nom = paste("provincias de", nombre_terr(ccaa_de(t))))
    else list(ids = grep("^PR", unique(panel$id), value = TRUE), nom = "provincias")
  } else list(ids = grep("^CA", unique(panel$id), value = TRUE), nom = "comunidades y ciudades autónomas")
  v <- function(ind) { d <- px(pares$ids, ind); d <- d[d$periodo == m & !is.na(d$var_m_pct), ]; setNames(d$var_m_pct, d$id) }
  va <- v("afiliacion"); vp <- v("paro")
  pos <- function(x, mejor_alto) if (t %in% names(x)) sum(if (mejor_alto) x > x[[t]] else x < x[[t]]) + 1L else NA
  es_a <- dato("ES", "afiliacion", m); es_p <- dato("ES", "paro", m)
  pct <- function(x) paste0(fmt_signo(round(x, 1), 1), "\u00a0%")
  txt <- c(
    if (!is.null(es_a) && !is.null(es_p))
      paste0("En España, la afiliación varía un ", pct(es_a$var_m_pct), " y el paro un ", pct(es_p$var_m_pct), "."),
    if (!is.na(pos(va, TRUE)) && !is.na(pos(vp, FALSE)))
      paste0("Entre las ", length(va), " ", pares$nom, ", ", nombre_terr(t), " ocupa el puesto ", pos(va, TRUE),
             " en evolución de la afiliación y el ", pos(vp, FALSE), " en la del paro (1 = la mejor)."))
  paste(txt, collapse = " ")
}

# Lectura breve: titular, hitos y tres o cuatro frases; los gráficos de debajo dan la evidencia
# Altas y bajas: van un mes por detrás de la afiliación media. Último mes publicado hasta m
mes_altas <- function(t, m) {
  d <- px(t, "altas_total"); d <- d[d$periodo <= m & !is.na(d$valor), ]
  if (nrow(d)) max(d$periodo) else NULL
}
movimientos_mes <- function(t, m) {
  ma <- mes_altas(t, m); if (is.null(ma)) return(NULL)
  al <- dato(t, "altas_total", ma); ba <- dato(t, "bajas_total", ma)
  fi <- dato(t, "fin_total", ma); me <- dato(t, "afiliacion", ma)
  if (is.null(al) || is.null(ba)) return(NULL)
  cuando <- if (ma == m) "En el mes" else paste0("En ", mes_largo(ma), ", último mes con altas y bajas publicadas,")
  txt <- paste0(cuando, " se registraron ", fmt_num(al$valor), " altas y ", fmt_num(ba$valor), " bajas en la Seguridad Social.")
  if (!is.null(fi) && !is.null(me)) {
    dif <- fi$valor - me$valor
    txt <- paste0(txt, " El último día ", if (ma == m) "del mes" else "de ese mes", " había ", fmt_num(fi$valor),
                  " personas afiliadas, ", fmt_num(abs(dif)), if (dif >= 0) " más" else " menos",
                  " que la media de ", meses_largo[as.integer(format(ma, "%m"))], ": el mes cerró ", if (dif >= 0) "por encima" else "por debajo", " de su nivel medio.")
  }
  txt
}

lectura_breve <- function(t, m) {
  l <- lectura_mes(t, m)
  if (is.null(l$a)) return(l)
  pct <- function(x) paste0(fmt_signo(round(x, 1), 1), "\u00a0%")
  # Porcentajes grandes sobre bases pequeñas: se avisa con las personas
  ojo <- Filter(Negate(is.null), list(
    if (abs(l$a$var_m_pct) >= 2 && abs(l$a$var_m_abs) < 1500) paste0("el ", pct(l$a$var_m_pct), " de la afiliación son ", fmt_num(abs(l$a$var_m_abs)), " personas"),
    if (abs(l$pa$var_m_pct) >= 3 && abs(l$pa$var_m_abs) < 1000) paste0("el ", pct(l$pa$var_m_pct), " del paro son ", fmt_num(abs(l$pa$var_m_abs)), " personas")))
  f1 <- paste(c(l$b$que$txt, comparacion_territorial(t, m),
                if (length(ojo)) paste0("Ojo con los porcentajes: ", paste(ojo, collapse = " y "), ".")), collapse = " ")
  f2 <- if (!is.null(l$b$estac)) paste(l$b$estac$txt, collapse = " ")
  # Cuando van en el mismo sentido: el indicio más claro y el recordatorio de que no miden lo mismo
  f3 <- if (isTRUE(l$mismo) && !is.null(l$b$porque)) {
    ind <- l$b$porque$txt
    paste(c(if (length(ind) > 2) ind[1], "Afiliación y paro no miden lo mismo: empleos (media del mes, por centro de trabajo) frente a personas inscritas el último día (por residencia)."), collapse = " ")
  } else if (!is.null(l$b$porque)) l$b$porque$txt[1]
  f4 <- tryCatch(movimientos_mes(t, m), error = function(e) NULL)
  # Quién explica el mes: sectores (afiliación y paro) y colectivos
  fs <- if (!is.null(l$b$sect)) paste(head(l$b$sect$txt, 2), collapse = " ")
  fc <- if (!is.null(l$b$col)) paste(l$b$col$txt, collapse = " ")
  list(titulo = l$titulo, hitos = l$hitos, bloques = list(list(et = NULL, txt = c(f1, f2, fs, fc, f3, f4))))
}

# ══════════════════════════════════════════════════════════════════════
#  UI
# ══════════════════════════════════════════════════════════════════════

# Tarjeta de gráfico. ancho: columnas de 12 en pantallas medianas; clase: columnas a medida
caja <- function(..., titulo = NULL, ancho = 12, clase = NULL) {
  div(class = if (is.null(clase)) paste0("col-12 col-md-", ancho) else clase,
      card(class = "caja", if (!is.null(titulo)) card_header(titulo), card_body(...)))
}
# Hueco de una caja de dato (se rellena desde el servidor)
valueBoxOutput <- function(id, ancho = NULL) div(class = "kpi-celda", uiOutput(id))
nota <- function(...) fluidRow(column(12, p(class = "nota", ...)))
seccion <- function(txt) fluidRow(column(12, h4(class = "seccion", txt)))
# Variación mensual a la izquierda e interanual a la derecha (en el móvil, una debajo de otra)
par_var <- function(id_m, id_a, alto) fluidRow(caja(ancho = 6, plotlyOutput(id_m, height = alto)),
                                               caja(ancho = 6, plotlyOutput(id_a, height = alto)))
# Bloque de Resumen: nivel, variación mensual e interanual en una fila (en pantallas grandes)
trio <- function(id_n, id_m, id_a, alto = "290px") fluidRow(
  caja(clase = "col-12 col-xl-4", plotlyOutput(id_n, height = alto)),
  caja(clase = "col-12 col-md-6 col-xl-4", plotlyOutput(id_m, height = alto)),
  caja(clase = "col-12 col-md-6 col-xl-4", plotlyOutput(id_a, height = alto)))

# Selector de variación: mensual o interanual (las barras van en %; las personas, en la etiqueta emergente)
selector_var <- function(id, interanual_primero = TRUE) fluidRow(column(12, div(class = "selector-var",
  radioButtons(paste0(id, "_per"), NULL, inline = TRUE,
               choices = if (interanual_primero) c("Variación interanual" = "a", "Variación mensual" = "m")
                         else c("Variación mensual" = "m", "Variación interanual" = "a")))))

# Mapas por pestaña: pocas opciones, cada una con su medida ya decidida.
# En volúmenes solo variaciones (el tamaño de cada territorio no es comparable);
# en pesos, el valor.
opciones_mapa <- list(
  map_afil = list("Variación interanual de la afiliación" = c("afiliacion", "a"),
                  "Variación mensual de la afiliación"    = c("afiliacion", "m"),
                  "Peso de las mujeres"                   = c("peso_mujeres_afil", "v"),
                  "Variación interanual de fijos discontinuos" = c("afil_ctr_fijo_disc", "a"),
                  "Peso de fijos discontinuos"            = c("peso_fijo_disc_afil", "v"),
                  "Peso de la jornada parcial"            = c("peso_parcial_afil", "v"),
                  "Jornada parcial entre las mujeres"     = c("peso_parcial_mujeres", "v"),
                  "Peso de menores de 25 años"            = c("peso_menores25_afil", "v"),
                  "Peso de 55 años y más"                 = c("peso_55ymas_afil", "v")),
  map_ext  = list("Variación interanual de la afiliación extranjera" = c("afil_extranjera", "a"),
                  "Peso sobre la afiliación total"                   = c("peso_extranjeros_afil", "v")),
  map_paro = list("Variación interanual del paro" = c("paro", "a"),
                  "Variación mensual del paro"    = c("paro", "m"),
                  "Peso de las mujeres"           = c("peso_mujeres_paro", "v"),
                  "Peso de menores de 25 años"    = c("peso_menores25_paro", "v"),
                  "Peso de extranjeros/as"        = c("peso_extranjeros_paro", "v")),
  map_con  = list("Temporalidad de la contratación"  = c("temporalidad", "v"),
                  "Variación interanual de los contratos" = c("contratos", "a")),
  map_pre  = list("Variación interanual de personas beneficiarias" = c("prestaciones", "a"),
                  "Peso de la prestación contributiva"             = c("peso_contributiva", "v"))
)
ui_mapa <- function(id) tagList(
  fluidRow(column(12, radioButtons(paste0(id, "_ind"), NULL, inline = TRUE, choices = names(opciones_mapa[[id]])))),
  fluidRow(caja(ancho = 7, plotlyOutput(paste0("g_", id), height = "520px")),
           caja(ancho = 5, uiOutput(paste0("r_", id, "_ui"))))
)

ui <- page_navbar(
  id = "tabs", window_title = "Empleo y paro · CCOO Castilla y León", fillable = FALSE, bg = "#FFFFFF", inverse = FALSE,
  theme = bs_theme(version = 5, primary = "#C8102E", bg = "#F6F7F9", fg = "#141A1F",
                   base_font = font_google("Inter", local = FALSE), "border-radius" = "0.75rem"),
  title = tags$a(href = "https://castillayleon.ccoo.es/", target = "_blank", title = "CCOO Castilla y León", class = "marca",
                 tags$img(src = "logo_ccoo.png", alt = "CCOO Castilla y León", class = "logo-ccoo"),
                 tags$span(class = "nombre-app", "Empleo y paro")),
  sidebar = sidebar(
    width = 290, open = "desktop", class = "lateral",
    selectInput("periodo", "Mes de referencia", choices = opciones_periodo, selected = opciones_periodo[1]),
    selectizeInput("territorio", "Territorio", choices = opciones_territorio("todo"), selected = "CA07"),
    selectInput("desglose", "Desglose", choices = opciones_desglose("CA07")),
    selectizeInput("comparacion", "Comparar con", choices = opciones_territorio("todo", TRUE, "CA07"), selected = "NINGUNO"),
    selectInput("ventana", "Periodo a mostrar",
                choices = c("13 meses" = 13, "25 meses" = 25, "5 años" = 61, "10 años" = 121, "Toda la serie" = 999),
                selected = 25),
    checkboxInput("mismo_mes", "Solo el mismo mes de cada año", FALSE),
    tags$div(class = "pie-lateral",
             tags$div("Fuentes: TGSS y SEPE"),
             tags$div(uiOutput("fecha_datos", inline = TRUE)),
             tags$a(href = "https://x.com/serherval", target = "_blank", rel = "noopener", class = "enlace-x",
                    icon("x-twitter"), " @serherval"))
  ),
  header = tagList(
    tags$head(tags$link(rel = "stylesheet", href = "carga.css"), tags$script(src = "carga.js")),
    script_locale_plotly(),
    # ¿Pantalla de móvil? Va como entrada desde el primer momento (casilla oculta que Shiny lee al
    # conectar), para que los gráficos no se dibujen dos veces: primero sin saberlo y luego sabiéndolo
    tags$input(id = "movil", type = "checkbox", style = "display:none", `aria-hidden` = "true", tabindex = "-1"),
    tags$script(HTML("document.getElementById('movil').checked = window.innerWidth < 768;")),
    # Y si cambia el tamaño de la ventana, se vuelve a avisar
    tags$script(HTML("
      (function() {
        var ultimo = window.innerWidth < 768;
        function avisar() {
          var m = window.innerWidth < 768;
          if (m !== ultimo && window.Shiny && Shiny.setInputValue) { ultimo = m; Shiny.setInputValue('movil', m); }
        }
        var t; window.addEventListener('resize', function() { clearTimeout(t); t = setTimeout(avisar, 300); });
      })();")),
    # Latido cada 25 s: evita que los proxies corten la conexión por inactividad
    tags$script(HTML("setInterval(function(){ if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue('latido', Date.now()); }, 25000);")),
    tags$head(tags$style(HTML("
      body { background: #F6F7F9; }
      /* Barra superior blanca: logo, nombre y pestañas */
      .navbar { background: #fff !important; border-bottom: 1px solid #E3E7EB; padding-top: 6px; padding-bottom: 6px;
                position: sticky; top: 0; z-index: 1030; }
      .navbar .marca { display: flex; align-items: center; gap: 12px; text-decoration: none; color: #141A1F; }
      /* Logo y título ocupan lo mismo que el menú lateral: la línea vertical cae justo sobre su borde
         y las pestañas empiezan donde empieza el contenido. Todo centrado en vertical. */
      .navbar { padding-left: 0 !important; }
      .navbar > .container-fluid { align-items: center; padding-left: 0 !important; margin-left: 0 !important; max-width: none; }
      .navbar .navbar-brand { display: flex; align-items: center; margin: 0; padding: 0 20px 0 24px; align-self: stretch; }
      @media (min-width: 1200px) {
        .navbar .navbar-brand { width: 290px; border-right: 1px solid #E3E7EB; margin-right: 16px; }
      }
      @media (min-width: 992px) and (max-width: 1199px) {
        .navbar .navbar-brand { border-right: 1px solid #E3E7EB; margin-right: 10px; padding-right: 14px; }
      }
      .navbar .navbar-nav { align-items: center; align-self: center; margin: 0; padding: 0; }
      .navbar .navbar-nav .nav-item { display: flex; align-items: center; }
      .navbar .navbar-nav .nav-link { margin: 0 !important; box-shadow: none; }
      .navbar .nav-link { line-height: 1.2; }

      .navbar .logo-ccoo { height: 42px; width: auto; display: block; }
      .navbar .nombre-app { font-weight: 700; font-size: 18px; letter-spacing: -.01em; }
      .navbar .nav-link { font-size: 14px; color: #4B5863 !important; padding: 8px 10px !important; border-radius: 8px; }
      .navbar .nav-link:hover { background: #F1F3F5; }
      .navbar .nav-link.active { color: #141A1F !important; font-weight: 600; background: #F1F3F5; }
      .navbar .nav-link .fa, .navbar .nav-link svg { margin-right: 4px; opacity: .75; }
      .btn-informe { background: #C8102E; color: #fff; border: 0; border-radius: 10px; font-weight: 600; font-size: 14px;
                     padding: 7px 14px; margin-left: 6px; white-space: nowrap;
                     display: inline-flex; align-items: center; gap: 6px; line-height: 1.2; height: 36px; margin-top: 0 !important; margin-bottom: 0 !important; }
      .navbar .nav-item.form-inline:has(.btn-informe) { margin: 0 !important; height: auto; }
      .navbar .nav-item:has(.btn-informe), .navbar .navbar-nav:has(.btn-informe) { align-self: center; padding: 0; margin: 0 !important; height: auto; display: flex; align-items: center; }
      .btn-informe:hover { background: #A50D26; color: #fff; }
      .txt-pdf-corto { display: none; }
      /* Panel lateral: selectores */
      .bslib-sidebar-layout > .sidebar { background: #fff; border-right: 1px solid #E3E7EB; }
      .lateral .control-label { font-size: 12.5px; color: #5D6973; font-weight: 500; margin-bottom: 3px; }
      .lateral .form-group, .lateral .shiny-input-container { margin-bottom: 4px; }
      .lateral .form-check-label, .lateral .checkbox label { font-size: 12.5px; white-space: nowrap; }
      /* Opciones largas (p. ej. «Provincias de Castilla-La Mancha») en una sola línea */
      .lateral .selectize-input > .item { white-space: nowrap; overflow: hidden; text-overflow: ellipsis;
                                          max-width: calc(100% - 14px); display: inline-block; vertical-align: middle; }
      .lateral #desglose + .selectize-control .selectize-input { font-size: 12.5px; padding-right: 26px; }
      .pie-lateral { margin-top: 18px; padding-top: 12px; border-top: 1px solid #E3E7EB; font-size: 12px; color: #5D6973;
                     line-height: 1.55; }
      .pie-lateral .enlace-x { color: #141A1F; font-size: 13px; text-decoration: none; display: inline-block; margin-top: 4px;
                               font-weight: 500; }
      .pie-lateral .enlace-x:hover { color: #C8102E; }
      .cabecera-pagina { padding: 18px 24px 0; }
      .bslib-page-navbar .tab-content, .main .tab-content { padding: 0 8px 24px; }
      .titulo-app { font-size: clamp(22px, 2.4vw, 32px); font-weight: 700; letter-spacing: -.015em; color: #141A1F;
                    margin: 0 0 12px; line-height: 1.15; }
      /* Tarjetas de los gráficos */
      .caja { margin-bottom: 16px; border: 1px solid #E3E7EB; border-radius: 14px; box-shadow: none; }
      .caja > .card-body { padding: 12px 12px 4px; }
      .caja > .card-header { background: transparent; border-bottom: 0; font-weight: 600; }
      h4.seccion { margin: 18px 4px 10px; font-weight: 700; font-size: 18px; color: #141A1F; letter-spacing: -.01em; }
      .nota { color: #5D6973; font-size: 12.5px; padding: 0 4px; }
      .lectura p { font-size: 15px; line-height: 1.6; margin-bottom: 8px; color: #2B3640; }
      .t-tit { font-weight: 600; font-size: 15px; margin: 2px 0 8px; color: #141A1F; }
      .t-tit .t-sub { display: block; font-weight: 400; font-size: 12.5px; color: #6B7780; }
      .tabla-reg-wrap { overflow-x: auto; }
      .tabla-reg { width: 100%; border-collapse: collapse; font-size: 14px; font-variant-numeric: tabular-nums; }
      .tabla-reg th { font-size: 12px; font-weight: 600; color: #5D6973; padding: 6px 10px; border-bottom: 1px solid #E3E7EB; white-space: nowrap; }
      .tabla-reg th.grupo { text-align: center; border-bottom: 1px solid #E3E7EB; }
      .tabla-reg td { padding: 8px 10px; border-bottom: 1px solid #F0F2F4; }
      .tabla-reg .num { text-align: right; white-space: nowrap; }
      .tabla-reg td.nom { font-weight: 600; color: #141A1F; }
      .tabla-reg tr.sub td.nom { font-weight: 400; padding-left: 28px; color: #2B3640; }
      .tabla-reg tr.sub td.nom::before { content: '—'; color: #A3ADB5; margin-right: 6px; }
      .tabla-reg td.sube { color: #1E6B3F; } .tabla-reg td.baja { color: #9B1C2B; }
      .tabla-reg .corto { display: none; }
      @media (max-width: 767px) { .tabla-reg { font-size: 12.5px; } .tabla-reg td, .tabla-reg th { padding: 6px 5px; }
                                  .tabla-reg .largo { display: none; } .tabla-reg .corto { display: inline; }
                                  .tabla-reg td.nom { white-space: nowrap; } .tabla-reg tr.sub td.nom { padding-left: 8px; } }
      .lectura p:last-child { margin-bottom: 0; }
      .lectura p.lectura-tit { font-weight: 700; font-size: 16px; color: #141A1F; margin-bottom: 4px; }
      .lectura .lectura-bloque { margin-bottom: 8px; }
      .hitos { display: flex; flex-wrap: wrap; gap: 6px; margin: 4px 0 8px; }
      .hito { font-size: 12.5px; line-height: 1.3; padding: 4px 10px; border-radius: 999px; border: 1px solid; }
      .hito-bien { background: #EAF6EF; border-color: #BFE3CC; color: #1E6B3F; }
      .hito-mal { background: #FCEDEE; border-color: #F2C6CA; color: #9B1C2B; }
      .hito-neutro { background: #F1F3F5; border-color: #DDE2E6; color: #4B5863; }
      .lectura p.lectura-et { font-weight: 600; font-size: 12px; text-transform: uppercase; letter-spacing: .04em; color: #5D6973; margin: 12px 0 2px; }
      @media (max-width: 767px) { .lectura p { font-size: 14px; } }
      .selector-var { display: flex; flex-wrap: wrap; gap: 4px 28px; margin: 2px 0 6px; }
      .selector-var .form-group, .selector-var .shiny-input-container { margin-bottom: 0; }
      .shiny-input-radiogroup .shiny-options-group { display: flex; flex-wrap: wrap; gap: 2px 18px; }
      /* Avisos */
      .alert-warning { background: #FFF7EA; color: #5A4210; border: 1px solid #F6E2BD; border-left: 4px solid #F0A020;
                       border-radius: 10px; font-size: 14px; }
      .alert-warning b { color: #3F2E08; }
      .aviso-linea { display: inline-block; margin: 0 0 10px; padding: 4px 12px; font-size: 13px; color: #5A4210;
                     background: #FFF7EA; border: 1px solid #F6E2BD; border-radius: 999px; }
      .aviso-linea b { color: #3F2E08; font-weight: 600; }
      .alert-info { background: #EEF5FB; color: #1F4766; border: 1px solid #D5E6F4; border-left: 4px solid #3C8DBC;
                    border-radius: 10px; }
      /* Cajas de datos: rejilla con todas del mismo ancho y alto */
      .fila-kpi { display: grid; grid-auto-rows: 1fr; gap: 12px; margin: 0 0 8px; }
      .kpi-3 { grid-template-columns: repeat(3, minmax(0, 1fr)); }
      .kpi-4 { grid-template-columns: repeat(4, minmax(0, 1fr)); }
      .kpi-6 { grid-template-columns: repeat(3, minmax(0, 1fr)); }
      .kpi-5 { grid-template-columns: repeat(5, minmax(0, 1fr)); }
      @media (max-width: 1250px) { .kpi-5 { grid-template-columns: repeat(3, minmax(0, 1fr)); } }
      @media (max-width: 1100px) { .kpi-4 { grid-template-columns: repeat(2, minmax(0, 1fr)); } }
      .kpi-celda, .kpi-celda > .shiny-html-output { display: flex; flex-direction: column; height: 100%; }
      .kpi { flex: 1; background: #fff; border: 1px solid #E3E7EB; border-radius: 14px; padding: 12px 14px 11px;
             display: flex; flex-direction: column; gap: 6px; }
      .kpi.pendiente { border: 2px solid #F0A020; }
      .kpi-lab { font-size: 13px; color: #5D6973; display: flex; flex-wrap: wrap; align-items: center; gap: 4px 8px; }
      .kpi-top { display: flex; align-items: flex-end; justify-content: space-between; gap: 8px; }
      .kpi-valor { font-size: clamp(22px, 1.4vw + 10px, 30px); font-weight: 700; letter-spacing: -.02em; line-height: 1.05;
                   color: #141A1F; white-space: nowrap; }
      .kpi-spark { width: 84px; height: 30px; flex: none; }
      .kpi-pendiente { font-size: 12.5px; font-weight: 600; color: #8A5300; background: #FDF0DA; padding: 1px 7px;
                       border-radius: 5px; white-space: nowrap; }
      .kpi-vars { display: grid; grid-template-columns: 1fr 1fr; gap: 6px; }
      .kpi-chip { border-radius: 9px; padding: 5px 8px; line-height: 1.25; min-width: 0; }
      .kpi-chip.buena  { background: #E5F4EC; color: #1B7F4F; }
      .kpi-chip.mala   { background: #FBE8E5; color: #C23B2C; }
      .kpi-chip.neutra { background: #EEF1F4; color: #4B5863; }
      .kpi-t { display: block; font-size: 11px; opacity: .8; }
      .kpi-p { display: block; font-size: 15px; font-weight: 700; white-space: nowrap; }
      .kpi-a { display: block; font-size: 12px; white-space: nowrap; }
      .kpi-extra { font-size: 12.5px; color: #5D6973; }
      /* Pantallas medianas: pestañas más juntas */
      /* Todo en una sola línea: sin iconos en pantallas medianas y «PDF» corto en las más estrechas */
      .navbar .navbar-collapse, .navbar .navbar-nav { flex-wrap: nowrap; }
      .navbar .nav-link { white-space: nowrap; }
      @media (max-width: 1599px) { .navbar .nav-link i, .navbar .nav-link svg { display: none; } }
      @media (min-width: 992px) and (max-width: 1150px) { .navbar .nombre-app { display: none; }
                                                          .navbar .nav-link { padding: 6px 5px !important; font-size: 12.5px; } }
      @media (max-width: 1400px) { .navbar .nav-link { font-size: 13px; padding: 7px 7px !important; } }
      @media (min-width: 992px) and (max-width: 1350px) { .txt-pdf-largo { display: none; } .txt-pdf-corto { display: inline; } }
      /* Móvil */
      @media (max-width: 767px) {
        .navbar .logo-ccoo { height: 34px; } .navbar .nombre-app { font-size: 16px; }
        .txt-pdf-largo { display: none; } .txt-pdf-corto { display: inline; }
        .cabecera-pagina { padding: 12px 12px 0; }
        .bslib-page-navbar .tab-content, .main .tab-content { padding: 0 0 16px; }
        .fila-kpi { grid-template-columns: repeat(2, minmax(0, 1fr)) !important; gap: 8px; }
        .kpi-6 { grid-auto-flow: column; grid-template-rows: repeat(3, auto); }
        .kpi { padding: 10px 10px 9px; } .kpi-spark { display: none; }
        .kpi-valor { font-size: 21px; } .kpi-p { font-size: 12.5px; } .kpi-a { font-size: 11px; }
        .kpi-lab { font-size: 12px; } .kpi-chip { padding: 4px 5px; } .kpi-vars { gap: 4px; }
        .kpi-pendiente { font-size: 11.5px; }
        h4.seccion { font-size: 16px; }
        .caja > .card-body { padding: 8px 6px 2px; }
        [id^='g_map_'] { height: 420px !important; }
        #g_ext_secciones { height: 900px !important; }
        #g_sect_paro { height: 560px !important; }
        #g_paro_var_grupos, #g_afil_var_grupos, #g_paro_var_grupos_m, #g_afil_var_grupos_m { height: 430px !important; }
        #g_sect_var, #g_sect_var_m { height: 400px !important; }
        #g_afil_secciones { height: 1050px !important; }
        #g_afil_contrato, #g_afil_contrato_m { height: 400px !important; }
      }
    "))),
    tags$div(class = "cabecera-pagina", uiOutput("aviso_actualizacion"), uiOutput("titulo"))
  ),


        # ── RESUMEN ──────────────────────────────────────────────────
        nav_panel("Resumen", value = "resumen", icon = icon("gauge"),
          uiOutput("aviso_resumen"),
          # Afiliación en la primera fila y paro en la segunda; en el móvil, afiliación a la
          # izquierda y paro a la derecha (la rejilla se rellena por columnas)
          div(class = "fila-kpi kpi-6", valueBoxOutput("kpi_afil", 4), valueBoxOutput("kpi_afil_muj", 4),
                   valueBoxOutput("kpi_afil_ext", 4),
                   valueBoxOutput("kpi_paro", 4), valueBoxOutput("kpi_paro_muj", 4), valueBoxOutput("kpi_paro_ext", 4)),
          fluidRow(caja(titulo = "Lectura del mes", div(class = "lectura", uiOutput("lectura")))),
          seccion("Afiliación a la Seguridad Social"),
          trio("g_res_afil", "g_res_vm_afil", "g_res_va_afil"),
          seccion("Paro registrado"),
          trio("g_res_paro", "g_res_vm_paro", "g_res_va_paro"),
          seccion("Afiliación y paro por sector"),
          par_var("g_res_sec_m", "g_res_psec_m", "400px"),
          seccion("Afiliación y paro por sexo"),
          par_var("g_res_sexo_afil", "g_res_sexo_paro", "290px"),
          seccion("Afiliación y paro por edad"),
          par_var("g_res_edad_afil", "g_res_edad_paro", "290px"),
          seccion("Afiliación y paro por nacionalidad"),
          par_var("g_res_nac_afil", "g_res_nac_paro", "290px"),
          seccion("Afiliación por régimen y tipo de contrato"),
          par_var("g_res_reg", "g_res_ctr", "290px"),
          seccion("Altas y bajas de afiliación"),
          par_var("g_res_altas", "g_res_saldo", "320px"),
          seccion("Afiliación y paro por territorio"),
          par_var("g_res_disp_m", "g_res_disp_a", "440px")
        ),

        # ── AFILIACIÓN ───────────────────────────────────────────────
        nav_panel("Afiliación total", value = "afiliacion", icon = icon("id-card"),
          seccion("Por régimen y tipo de contrato"),
          fluidRow(caja(uiOutput("t_afil_regimen"))),
          nota("Tipo de contrato: Régimen General sin los sistemas especiales agrario y de hogar. Indefinidos permanentes = indefinidos a tiempo ",
               "completo y parcial; temporales incluye formación y prácticas. No se muestran «otros contratos», por eso los tres no suman exactamente el total."),
          seccion("Por sexo"),
          fluidRow(caja(ancho = 6, plotlyOutput("g_afil_sexo", height = "300px")),
                   caja(ancho = 6, plotlyOutput("g_afil_peso_mujeres", height = "300px"))),
          seccion("Por edad"),
          fluidRow(caja(plotlyOutput("g_afil_edad", height = "300px"))),
          fluidRow(caja(ancho = 6, plotlyOutput("g_afil_peso_jovenes", height = "300px")),
                   caja(ancho = 6, plotlyOutput("g_afil_peso_mayores", height = "300px"))),
          seccion("Jornada parcial"),
          fluidRow(caja(ancho = 6, plotlyOutput("g_afil_parcial", height = "300px")),
                   caja(ancho = 6, plotlyOutput("g_afil_parcial_sexo", height = "300px"))),
          par_var("g_afil_parcial_m", "g_afil_parcial_a", "300px"),
          nota("Jornada: Régimen General, contratos indefinidos y temporales a tiempo completo o parcial ",
               "(sin fijos discontinuos ni contratos formativos, que no se publican por jornada)."),
          seccion("Fijos discontinuos"),
          fluidRow(caja(ancho = 6, plotlyOutput("g_afil_fd", height = "300px")),
                   caja(ancho = 6, plotlyOutput("g_afil_peso_fd", height = "300px"))),
          par_var("g_afil_fd_m", "g_afil_fd_a", "300px"),
          seccion("Sistema Especial Agrario"),
          fluidRow(caja(ancho = 6, plotlyOutput("g_afil_sea", height = "300px")),
                   caja(ancho = 6, plotlyOutput("g_afil_peso_sea", height = "300px"))),
          nota("Entre una campaña y otra, las personas del Sistema Especial Agrario pueden seguir afiliadas como inactivas: ",
               "cuentan en la afiliación total aunque no estén trabajando."),
          seccion("Variación por grupo"),
          par_var("g_afil_var_grupos_m", "g_afil_var_grupos", "320px"),
          seccion("Por tipo de contrato"),
          par_var("g_afil_contrato_m", "g_afil_contrato", "320px"),
          fluidRow(caja(plotlyOutput("g_afil_peso_temporal", height = "300px"))),
          nota("Tipo de contrato: Régimen General sin los sistemas especiales agrario y de hogar. ",
               "Indefinidos permanentes = indefinidos a tiempo completo y parcial; temporales incluye formación y prácticas."),
          seccion("Por sección de actividad"),
          fluidRow(caja(
            div(class = "selector-var",
              radioButtons("afil_sec_per", "Periodo:", inline = TRUE,
                           choices = c("Variación mensual" = "m", "Variación interanual" = "a")),
              radioButtons("afil_sec_reg", "Régimen:", inline = TRUE, selected = "sin_se",
                           choices = c("R. General sin S.E." = "sin_se", "R. General (con S.E.)" = "general",
                                       "Todos los regímenes" = "todos")),
              # En secciones sí se puede elegir la unidad: ordenar por % sube secciones pequeñas
              radioButtons("afil_sec_uni", "Variación:", inline = TRUE, choices = c("En %" = "pct", "En personas" = "abs"))),
            plotlyOutput("g_afil_secciones", height = "620px"))),
          nota("Secciones de actividad: el sistema especial agrario va en Agricultura y el de hogar en Hogares. ",
               "Hasta 2025, CNAE-2009; desde 2026, CNAE-2025. No se comparan meses con clasificaciones distintas."),
          seccion("Por territorio"),
          ui_mapa("map_afil")
        ),

        # ── AFILIACIÓN EXTRANJERA ────────────────────────────────────
        nav_panel("Afiliación extranjera", value = "extranjera", icon = icon("earth-europe"),
          uiOutput("aviso_ext"),
          div(class = "fila-kpi kpi-4", valueBoxOutput("kpi_ext_afil", 3), valueBoxOutput("kpi_ext_peso", 3),
                   valueBoxOutput("kpi_ext_ue", 3), valueBoxOutput("kpi_ext_no_ue", 3)),
          fluidRow(caja(ancho = 6, plotlyOutput("g_ext_serie", height = "320px")),
                   caja(ancho = 6, plotlyOutput("g_ext_va", height = "320px"))),
          fluidRow(caja(ancho = 6, plotlyOutput("g_ext_peso", height = "320px")),
                   caja(ancho = 6, plotlyOutput("g_ext_peso_mujeres", height = "320px"))),
          seccion("Por origen y sexo"),
          fluidRow(caja(plotlyOutput("g_ext_origen", height = "300px"))),
          fluidRow(caja(ancho = 6, plotlyOutput("g_ext_ue_sexo", height = "300px")),
                   caja(ancho = 6, plotlyOutput("g_ext_no_ue_sexo", height = "300px"))),
          fluidRow(caja(plotlyOutput("g_ext_peso_mujeres_origen", height = "300px"))),
          seccion("Autónomos y autónomas"),
          fluidRow(caja(ancho = 6, plotlyOutput("g_ext_autonomos", height = "300px")),
                   caja(ancho = 6, plotlyOutput("g_ext_peso_autonomos", height = "300px"))),
          nota("Autónomos/as: Régimen Especial de Trabajadores Autónomos, incluido el Sistema Especial ",
               "de Trabajadores Agrarios por cuenta propia (SETA). El peso se calcula sobre el total de ",
               "personas afiliadas a ese régimen en el mismo territorio."),
          seccion("Por territorio"),
          ui_mapa("map_ext"),
          seccion("Por sección de actividad"),
          fluidRow(
            column(4, radioButtons("sec_reg", "Régimen:", inline = TRUE,
                                   choices = c("Todos los regímenes" = "todos", "Régimen General" = "general"))),
            column(8, radioButtons("sec_vista", "Mostrar:", inline = TRUE,
                                   choices = c("Personas afiliadas", "Peso en la sección (%)",
                                               "Variación interanual (%)", "Variación interanual (personas)", "Reparto entre secciones (%)")))
          ),
          fluidRow(caja(plotlyOutput("g_ext_secciones", height = "600px"))),
          nota("Datos desde 2012. «Régimen General» incluye a las personas del Sistema Especial Agrario, que aparecen ",
               "en Agricultura, y a las del Sistema Especial de Hogar, que aparecen en Actividades de los hogares. ",
               "En 2026 la clasificación de actividades cambió (de la CNAE-2009 a la CNAE-2025) y las secciones ",
               "ya no son las mismas, así que no se comparan meses de antes y de después del cambio: durante 2026 ",
               "las variaciones se calculan frente a enero de 2026, no frente al mismo mes del año anterior.")
        ),

        # ── PERFIL DEL PARO ──────────────────────────────────────────
        nav_panel("Perfil del paro", value = "perfil", icon = icon("users"),
          seccion("Por sexo"),
          fluidRow(caja(ancho = 6, plotlyOutput("g_paro_sexo", height = "300px")),
                   caja(ancho = 6, plotlyOutput("g_paro_peso_mujeres", height = "300px"))),
          seccion("Por edad"),
          fluidRow(caja(ancho = 6, plotlyOutput("g_paro_edad", height = "300px")),
                   caja(ancho = 6, plotlyOutput("g_paro_peso_menores", height = "300px"))),
          seccion("Por nacionalidad"),
          fluidRow(caja(ancho = 6, plotlyOutput("g_paro_nac", height = "300px")),
                   caja(ancho = 6, plotlyOutput("g_paro_peso_ext", height = "300px"))),
          fluidRow(caja(uiOutput("origen_ui"))),
          seccion("Variación por grupo"),
          par_var("g_paro_var_grupos_m", "g_paro_var_grupos", "320px"),
          seccion("Por territorio"),
          ui_mapa("map_paro"),
          nota("El paro de personas extranjeras por zona de origen (país comunitario o extracomunitario) ",
               "solo se publica por comunidad autónoma y para España, no por provincia.")
        ),

        # ── SECTORES ─────────────────────────────────────────────────
        nav_panel("Sectores", value = "sectores", icon = icon("industry"),
          par_var("g_sect_var_m", "g_sect_var", "340px"),
          fluidRow(caja(ancho = 6, plotlyOutput("g_sect_cuota_afil", height = "340px")),
                   caja(ancho = 6, plotlyOutput("g_sect_cuota", height = "340px"))),
          seccion("Paro registrado por sector"),
          fluidRow(caja(plotlyOutput("g_sect_paro", height = "440px"))),
          seccion("Afiliación por sector"),
          fluidRow(caja(plotlyOutput("g_sect_afil", height = "440px"))),
          nota("Cada panel tiene su propia escala, para que se vea la evolución de los sectores pequeños. ",
               "La afiliación por sector incluye Régimen General (con los sistemas especiales agrario y de hogar) ",
               "y Autónomos; quedan fuera Mar y Carbón. El paro por sector es el del último empleo. ",
               "Hasta diciembre de 2025 la actividad se clasifica con la CNAE-2009 y desde enero de 2026 con la CNAE-2025: ",
               "no se comparan periodos con clasificaciones distintas, así que en 2026 la variación se mide desde enero de 2026.")
        ),

        # ── CONTRATOS ────────────────────────────────────────────────
        nav_panel("Contratación", value = "contratos", icon = icon("file-contract"),
          div(class = "fila-kpi kpi-3", valueBoxOutput("kpi_contr_total", 4), valueBoxOutput("kpi_contr_indef", 4),
                   valueBoxOutput("kpi_contr_temp", 4)),
          fluidRow(caja(ancho = 6, plotlyOutput("g_contratos", height = "330px")),
                   caja(ancho = 6, plotlyOutput("g_peso_indef", height = "330px"))),
          seccion("Por territorio"),
          ui_mapa("map_con")
        ),

        # ── PRESTACIONES ─────────────────────────────────────────────
        nav_panel("Prestaciones", value = "prestaciones", icon = icon("hand-holding-heart"),
          div(class = "fila-kpi kpi-5", valueBoxOutput("kpi_prest_total", 4), valueBoxOutput("kpi_prest_contr", 2),
                   valueBoxOutput("kpi_prest_subs", 2), valueBoxOutput("kpi_prest_rai", 2),
                   valueBoxOutput("kpi_prest_agr", 2)),
          fluidRow(caja(ancho = 6, plotlyOutput("g_prest_estructura", height = "320px")),
                   caja(ancho = 6, plotlyOutput("g_prest_cobertura", height = "320px"))),
          seccion("Personas beneficiarias por tipo"),
          fluidRow(caja(plotlyOutput("g_prest_paneles", height = "420px"))),
          seccion("Por territorio"),
          ui_mapa("map_pre")
        ),
  nav_spacer(),
  nav_item(downloadButton("btn_informe", tagList(tags$span(class = "txt-pdf-largo", "Informe PDF"),
                                                tags$span(class = "txt-pdf-corto", "PDF")),
                          icon = icon("file-pdf"), class = "btn-informe"))
)

# ══════════════════════════════════════════════════════════════════════
#  SERVER
# ══════════════════════════════════════════════════════════════════════

server <- function(input, output, session) {
  # Si se corta la conexión un momento (wifi, móvil, suspensión), se reconecta sola
  session$allowReconnect(TRUE)

  # ── Recarga de datos cuando termina la actualización en segundo plano ──
  version_datos <- reactivePoll(
    5000, session,
    checkFunc = function() if (file.exists(ruta_panel)) file.mtime(ruta_panel) else NA,
    # Solo se vuelve a leer el fichero si ha cambiado desde la última carga (no en cada sesión nueva:
    # leer y preparar casi un millón de filas cuesta un par de segundos)
    valueFunc = function() {
      m <- if (file.exists(ruta_panel)) file.mtime(ruta_panel) else NA
      if (!identical(m, mtime_cargado)) cargar_datos()
      mtime_cargado
    }
  )
  # Solo cambia (y repinta el aviso) cuando cambia el estado, no cada 3 segundos
  estado <- reactivePoll(3000, session, checkFunc = estado_bg, valueFunc = estado_bg)
  # Respaldo de GitHub: al abrir la app y cada 30 minutos, mira si falta el último mes publicado
  # (cada 2 minutos en la ventana de publicación, los días 2 a 7 de 9:00 a 10:30)
  observe({ invalidateLater(if (ventana_publicacion()) 2 * 60 * 1000 else 30 * 60 * 1000); comprobar_actualizacion() })

  # La interfaz se construye una sola vez, al arrancar la app, con los meses que había entonces.
  # Cada sesión compara con lo que le enseñó su propia interfaz: así, quien entra después de una
  # actualización (hecha por otra sesión o por GitHub) ve directamente el último mes.
  opciones_sesion <- opciones_ui
  observeEvent(version_datos(), {
    nuevas <- periodos_disponibles()
    if (identical(nuevas, opciones_sesion)) return()
    actual <- isolate(input$periodo)
    sel <- if (is.null(actual) || !actual %in% nuevas || actual == opciones_sesion[1]) nuevas[1] else actual
    aviso <- !is.null(actual)   # al abrir la página no hace falta avisar
    opciones_sesion <<- nuevas
    updateSelectInput(session, "periodo", choices = nuevas, selected = sel)
    if (aviso) showNotification(paste("Datos actualizados hasta", names(nuevas)[1]), type = "message", duration = 8)
  })

  output$aviso_actualizacion <- renderUI({
    if (estado() != "en_curso") return(NULL)
    tags$div(class = "alert alert-info", style = "margin-bottom:10px;", icon("rotate"),
             " Comprobando si hay datos nuevos de TGSS y SEPE. Si los hay, la página se actualizará sola en uno o dos minutos.")
  })
  output$fecha_datos <- renderUI({
    version_datos()
    tagList("Actualizado: ", format(datos$actualizado, "%d/%m/%Y"))
  })

  per    <- reactive({ version_datos(); as.Date(req(input$periodo)) })
  # Vista «mismo mes de cada año»: se queda con el mes de referencia de cada año
  filtro_mes <- function(d) {
    if (isTRUE(input$mismo_mes) && nrow(d)) d[format(d$periodo, "%m") == format(per(), "%m"), ] else d
  }
  serie_v <- function(ids, inds, hasta = per()) filtro_mes(serie(ids, inds, desde(), hasta))
  observeEvent(input$mismo_mes, {
    if (isTRUE(input$mismo_mes)) updateSelectInput(session, "ventana", selected = 999)
  }, ignoreInit = TRUE)
  desde  <- reactive(per() %m-% months(as.integer(input$ventana) - 1))
  terr   <- reactive(req(input$territorio))
  # En el análisis nacional no hay comparación (España consigo misma)
  # «Sin comparación» (NINGUNO) equivale a comparar el territorio consigo mismo: sin comparación
  comp   <- reactive(if (identical(input$comparacion, "NINGUNO")) terr() else req(input$comparacion))
  # Desglose de mapas, rankings y dispersión según el territorio
  desg   <- reactive(vista_desglose(terr(), input$desglose))
  ids_tc <- reactive(unique(c(terr(), comp())))
  hay_comp <- reactive(comp() != terr())

  # ── Territorio → opciones de desglose y de comparación ──
  # Por defecto, sin comparación. Si eliges una a mano, se respeta al cambiar de territorio
  # (salvo que coincida con el nuevo). El desglose vuelve a su primera opción.
  ultimo <- reactiveValues(comp_auto = "NINGUNO", comp_manual = FALSE)
  poner_comp <- function(valor, excluir) {
    ultimo$comp_auto <- valor
    updateSelectizeInput(session, "comparacion", choices = opciones_territorio("todo", TRUE, excluir), selected = valor)
  }
  observeEvent(input$territorio, {
    id <- input$territorio
    req(nzchar(id %||% ""), id %in% territorios$id)
    updateSelectInput(session, "desglose", choices = opciones_desglose(id))
    actual <- isolate(input$comparacion)
    manual <- isolate(ultimo$comp_manual) && !identical(actual, id)
    poner_comp(if (manual) actual else "NINGUNO", id)
  }, ignoreInit = TRUE)
  observeEvent(input$comparacion, {
    if (!identical(input$comparacion, ultimo$comp_auto)) ultimo$comp_manual <- TRUE
  }, ignoreInit = TRUE)


  # ── Informe PDF con lo que se ve en el dashboard ─────────────────
  output$btn_informe <- downloadHandler(
    filename = function() paste0("informe_mercado_trabajo_", gsub("[^A-Za-z0-9]+", "_", iconv(nombre_terr(terr()), to = "ASCII//TRANSLIT")),
                                 "_", format(per(), "%Y_%m"), ".pdf"),
    content = function(file) {
      withProgress(message = "Preparando el informe…", value = 0.3, {
        generar_informe(file, list(
          panel = panel, secciones = secciones, geo = geo, logo = logo_informe,
          terr = terr(), comp = comp(), per = per(), per_ext = per_ext(), desde = desde(),
          desglose = desg(),
          lectura = frases_lectura(terr(), comp(), per())))
      })
    })


  output$titulo <- renderUI({
    tags$div(class = "titulo-app",
             paste0("Mercado de trabajo · ", nombre_terr(terr()), " · ", toupper(mes_largo(per()))),
             if (hay_logo) tags$img(src = "logo_ccoo.jpg", height = "48px", style = "position:absolute; right:0; top:0;"))
  })

  # ── Utilidades de series ─────────────────────────────────────────
  s1 <- function(id, ind, col = "valor", hasta = per()) {
    serie_v(id, ind, hasta) |> arrange(periodo) |> transmute(periodo, y = .data[[col]]) |> filter(!is.na(y))
  }
  # Línea del territorio (continua) y de la comparación (puntos)
  lineas_tc <- function(ind, titulo, dec = NULL, sufijo = NULL, col = "valor") {
    dec <- dec %||% info_ind(ind)$dec
    sufijo <- sufijo %||% (if (es_ratio(ind)) " %" else "")
    d <- s1(terr(), ind, col)
    if (!nrow(d)) return(grafico_vacio())
    p <- plot_ly() |> linea(d, nombre_terr(terr()), col_afil, dec = dec, sufijo = sufijo)
    if (hay_comp()) p <- p |> linea(s1(comp(), ind, col), nombre_terr(comp()), col_comp, dec = dec, dash = "dot", sufijo = sufijo)
    maquetar(p, titulo, fechas = d$periodo, formato_y = if (dec == 0 && !grepl("%", sufijo)) ",.0f" else ",.1f")
  }
  # Volúmenes: el territorio en el eje izquierdo y la comparación (puntos) en el
  # derecho, cada uno con su escala, para que ninguna serie parezca plana
  # Nivel: solo el territorio elegido. Con dos ejes, cómo se cruzan las líneas dependería
  # de las escalas y no de los datos; la comparación va en los gráficos de variación.
  nivel_tc <- function(ind, titulo, color = col_afil) {
    d <- s1(terr(), ind); if (!nrow(d)) return(grafico_vacio())
    r <- range(d$y, na.rm = TRUE); r <- r + diff(r) * c(-0.08, 0.08)
    plot_ly() |>
      add_trace(data = d, x = ~periodo, y = ~y, type = "scatter", mode = "lines", fill = "tozeroy", line = list(width = 0),
                fillcolor = paste0(color, "1F"), hoverinfo = "skip", showlegend = FALSE) |>
      linea(d, nombre_terr(terr()), color) |>
      maquetar(paste(titulo, "·", nombre_terr(terr())), fechas = d$periodo) |>
      layout(showlegend = FALSE, yaxis = list(range = r))
  }
  # Mujeres y hombres: dos líneas, cada una con su área suave (no apiladas: cada línea es su propio total)
  por_sexo <- function(dm, dh, titulo) {
    r <- range(c(dm$y, dh$y), na.rm = TRUE); r <- r + diff(r) * c(-0.08, 0.08)
    area <- function(p, d, col) add_trace(p, data = d, x = ~periodo, y = ~y, type = "scatter", mode = "lines", fill = "tozeroy",
                                          line = list(width = 0), fillcolor = paste0(col, "1F"), hoverinfo = "skip", showlegend = FALSE)
    plot_ly() |> area(dm, "#8E44AD") |> area(dh, "#16A085") |> linea(dm, "Mujeres", "#8E44AD") |> linea(dh, "Hombres", "#16A085") |>
      maquetar(paste(titulo, "·", nombre_terr(terr())), fechas = dm$periodo) |>
      layout(yaxis = list(range = r))
  }
  # Barras de variación del territorio + línea de puntos de la comparación
  barras_var <- function(ind, tipo = c("a", "m"), titulo, unidad = "pct") {
    tipo <- match.arg(tipo)
    col <- if (es_ratio(ind) || info_ind(ind)$tipo == "saldo" || unidad == "abs") paste0("var_", tipo, "_abs") else paste0("var_", tipo, "_pct")
    suf <- if (grepl("pct", col)) " %" else if (es_ratio(ind)) " pp" else ""
    # En %, la etiqueta emergente añade la variación en personas
    con_personas <- function(d, id) {
      if (suf != " %") return(paste0(fmt_signo(d$y, if (suf == "") 0 else 1), suf))
      a <- s1(id, ind, paste0("var_", tipo, "_abs"))
      paste0(fmt_signo(d$y, 1, " %"), " · ", fmt_signo(a$y[match(d$periodo, a$periodo)], 0), " personas")
    }
    dt <- s1(terr(), ind, col)
    if (!nrow(dt)) return(grafico_vacio())
    p <- plot_ly() |>
      add_trace(data = dt, x = ~periodo, y = ~y, type = "bar", name = nombre_terr(terr()),
                marker = list(color = color_variacion(dt$y, info_ind(ind)$sentido)),
                customdata = con_personas(dt, terr()),
                hovertemplate = paste0(nombre_terr(terr()), ": %{customdata}<extra></extra>"))
    if (hay_comp() && suf != "") {
      dc <- s1(comp(), ind, col)
      p <- p |> add_trace(data = dc, x = ~periodo, y = ~y, type = "scatter", mode = "lines", name = nombre_terr(comp()),
                          line = list(color = col_comp, dash = "dot", width = 2), customdata = con_personas(dc, comp()),
                          hovertemplate = paste0(nombre_terr(comp()), ": %{customdata}<extra></extra>"))
    }
    maquetar(p, titulo, fechas = dt$periodo, eje_y = trimws(suf), formato_y = if (grepl("%|pp", suf)) ",.1f" else ",.0f")
  }
  # Paneles pequeños (una serie por panel, cada una con su eje) con el mismo aspecto que el
  # resto: título con el territorio debajo y un solo color
  paneles_ind <- function(inds, nombres, colores = paleta, ncol = 2, id = terr(), titulo = NULL) {
    p <- paneles(setNames(lapply(inds, function(i) s1(id, i)), nombres), colores = colores[1],
                 ncol = if (es_movil()) min(ncol, 2) else ncol)
    if (is.null(titulo)) return(p)
    p |> layout(title = list(text = paste(titulo, "·", nombre_terr(id)), x = 0.01, xanchor = "left"),
                margin = list(t = if (es_movil()) 105 else 95))
  }
  # Barras de variación por grupos (mensual o interanual) en %, comparadas con el otro
  # territorio; la variación en personas va en la etiqueta emergente.
  barras_grupos <- function(grupos, titulo, tipo = "a", unidad = "pct") {
    ids <- ids_tc()
    d <- px(ids, names(grupos)) |> filter(periodo == per())
    if (!nrow(d)) return(grafico_vacio())
    series <- lapply(ids, function(i) {
      dd <- d |> filter(id == i); k <- match(names(grupos), dd$indicador)
      list(nombre = nombre_terr(i), v = dd[[paste0("var_", tipo, "_pct")]][k], abs = dd[[paste0("var_", tipo, "_abs")]][k],
           color = if (i == terr()) col_afil else "#BDBDBD")
    })
    barras_categorias(unname(grupos), series, titulo)
  }
  titulo_grupos <- function(txt, v) paste0(txt, " · ", txt_var(v$per, v$uni), " · ", etiqueta_mes(per()))

  # ── KPI ──────────────────────────────────────────────────────────
  # Caja de dato: título y valor arriba; debajo, la variación del mes (izquierda) y del
  # año (derecha) en recuadros verdes o rojos según sea buena o mala para el indicador
  # (grises si no se valora). Con el dato atrasado, borde amarillo y «⏳ Datos de …».
  caja_kpi <- function(valor, etiqueta, cuerpo = "", pendiente = NULL, spark = "") {
    HTML(paste0("<div class='kpi", if (!is.null(pendiente)) " pendiente", "'>",
                "<div class='kpi-lab'><span>", etiqueta, "</span>",
                if (!is.null(pendiente)) paste0("<span class='kpi-pendiente'>⏳ ", pendiente, "</span>"), "</div>",
                "<div class='kpi-top'><div class='kpi-valor'>", valor, "</div>", spark, "</div>", cuerpo, "</div>"))
  }
  # Mini-evolución de los últimos 13 meses: verde o roja según la tendencia sea buena o mala
  mini_serie <- function(ind, id, hasta, sentido) {
    v <- panel |> filter(id == !!id, indicador == ind, periodo <= hasta, periodo > hasta %m-% months(13), !is.na(valor)) |>
      arrange(periodo) |> pull(valor)
    if (length(v) < 3) return("")
    W <- 84; H <- 30; r <- range(v); y <- if (diff(r) == 0) rep(H / 2, length(v)) else H - 3 - (H - 6) * (v - r[1]) / diff(r)
    x <- seq(0, W, length.out = length(v))
    col <- if (sentido == 0) "#4B5863" else if ((tail(v, 1) - v[1]) * sentido >= 0) "#1B7F4F" else "#C23B2C"
    paste0("<svg class='kpi-spark' viewBox='0 0 ", W, " ", H, "' aria-hidden='true'><polyline fill='none' stroke='", col,
           "' stroke-width='1.8' stroke-linejoin='round' points='", paste(sprintf("%.1f,%.1f", x, y), collapse = " "),
           "'/><circle cx='", W, "' cy='", sprintf("%.1f", tail(y, 1)), "' r='2.6' fill='", col, "'/></svg>")
  }
  kpi <- function(ind, icono = NULL, etiqueta = NULL, extra = NULL, id = terr()) {
    cat <- info_ind(ind)
    r   <- dato(id, ind, per())
    etiqueta <- etiqueta %||% cat$etiqueta
    pendiente <- FALSE
    if (is.null(r)) {
      r <- dato_ult(id, ind, per())
      pendiente <- !is.null(r)
    }
    if (is.null(r)) return(caja_kpi("s/d", etiqueta, paste0("Sin dato para ", mes_largo(per()))))
    ratio <- cat$tipo == "ratio"
    bloque <- function(titulo, abs, pct) {
      flecha <- if (is.na(abs) || abs == 0) "" else if (abs > 0) "▲ " else "▼ "
      clase <- if (is.na(abs) || abs == 0 || cat$sentido == 0) "neutra" else if (abs * cat$sentido > 0) "buena" else "mala"
      principal <- if (ratio) fmt_signo(abs, 1, "\u00a0pp") else if (cat$tipo == "saldo") fmt_signo(abs, 0) else fmt_signo(pct, 1, "\u00a0%")
      segunda <- if (ratio || cat$tipo == "saldo") "" else paste0("<span class='kpi-a'>", fmt_signo(abs, 0), "</span>")
      paste0("<div class='kpi-chip ", clase, "'><span class='kpi-t'>", titulo, "</span>",
             "<span class='kpi-p'>", flecha, principal, "</span>", segunda, "</div>")
    }
    valor <- paste0(fmt_num(r$valor, cat$dec), if (ratio && grepl("%", cat$etiqueta)) " %" else "")
    cuerpo <- paste0("<div class='kpi-vars'>", bloque("Mes", r$var_m_abs, r$var_m_pct),
                     bloque("Año", r$var_a_abs, r$var_a_pct), "</div>",
                     if (length(extra)) paste0("<div class='kpi-extra'>", paste(extra, collapse = "<br>"), "</div>"))
    caja_kpi(valor, etiqueta, cuerpo, if (pendiente) mes_corto_ref(r$periodo, per()),
             spark = mini_serie(ind, id, r$periodo, cat$sentido))
  }
  extra_pct <- function(ind, texto) {
    d <- dato(terr(), ind, per()) %||% dato_ult(terr(), ind, per())
    if (is.null(d)) NULL else paste0(texto, fmt_num(d$valor, 1), " %",
                                     if (d$periodo < per()) paste0(" (", str_mes(d$periodo), ")"))
  }

  output$kpi_afil      <- renderUI(kpi("afiliacion", "users", "Afiliación media"))
  output$kpi_paro      <- renderUI(kpi("paro", "user-minus", "Paro registrado"))
  output$kpi_paro_muj  <- renderUI(kpi("paro_mujeres", "venus", "Paro registrado · Mujeres",
                                             extra = extra_pct("peso_mujeres_paro", "Peso en el paro: ")))
  output$kpi_contratos <- renderUI(kpi("contratos", "file-signature", extra = extra_pct("temporalidad", "Temporales: ")))
  output$kpi_afil_ext  <- renderUI(kpi("afil_extranjera", "globe",
                                             extra = extra_pct("peso_extranjeros_afil", "Peso en la afiliación: ")))
  output$kpi_paro_ext  <- renderUI(kpi("paro_extranjeros", "globe", "Paro registrado · Extranjeros/as",
                                             extra = extra_pct("peso_extranjeros_paro", "Peso en el paro: ")))
  output$kpi_afil_muj  <- renderUI(kpi("afil_mujeres", "venus", "Afiliación · Mujeres",
                                             extra = extra_pct("peso_mujeres_afil", "Peso en la afiliación: ")))
  output$kpi_prest     <- renderUI(kpi("prestaciones", "hand-holding-heart",
                                             extra = extra_pct("peso_contributiva", "Contributivas: ")))

  # Caché compartida entre sesiones para lo que se ve al entrar (Resumen): si otra persona ya
  # pidió el mismo territorio, mes y opciones, se sirve sin volver a calcular
  clave_resumen <- reactive(list(terr(), comp(), as.character(per()), input$ventana, isTRUE(input$mismo_mes),
                                 input$desglose, es_movil(), format(datos$actualizado)))
  # (con «...» se añade lo que distingue a gráficos con el mismo código, p. ej. mensual/interanual:
  # si no, compartirían la misma entrada de la caché)
  cachea <- function(r, ...) bindCache(r, clave_resumen(), ...)

  # ── Lectura del mes: por qué se mueven afiliación y paro ─────────
  output$lectura <- cachea(renderUI({
    version_datos()
    l <- lectura_breve(terr(), per())
    tagList(if (!is.null(l$titulo)) tags$p(class = "lectura-tit", l$titulo),
            if (length(l$hitos)) tags$div(class = "hitos", lapply(l$hitos, function(h)
              tags$span(class = paste("hito", c("hito-mal", "hito-neutro", "hito-bien")[sign(h$val) + 2]), h$chip))),
            lapply(l$bloques, function(b) tags$div(class = "lectura-bloque",
              if (!is.null(b$et)) tags$p(class = "lectura-et", b$et), lapply(b$txt, tags$p))))
  }))

  # ── RESUMEN: gráficos ────────────────────────────────────────────
  output$g_res_afil <- cachea(renderPlotly({
    nivel_tc("afiliacion", "Afiliación media", col_afil)
  }))
  output$g_res_paro <- cachea(renderPlotly({
    nivel_tc("paro", "Paro registrado", col_paro)
  }))
  txt_var <- function(per, uni = "pct") paste0(if (per == "m") "variación mensual" else "variación interanual",
                                               if (uni == "abs") " (personas)" else " (%)")
  sel_var <- function(id) list(per = input[[paste0(id, "_per")]] %||% "a", uni = "pct")
  for (tp in c("m", "a")) local({
    tp <- tp
    output[[paste0("g_res_v", tp, "_afil")]] <- cachea(renderPlotly(barras_var("afiliacion", tp, paste("Afiliación ·", txt_var(tp)))), tp)
    output[[paste0("g_res_v", tp, "_paro")]] <- cachea(renderPlotly(barras_var("paro", tp, paste("Paro registrado ·", txt_var(tp)))), tp)
    output[[paste0("g_res_disp_", tp)]] <- cachea(renderPlotly(dispersion_af_paro(tp)), tp)
  })


  # ── Colectivos, régimen y contrato: rosco con el peso y barras con la variación mensual ─
  # grupos: indicador = c(etiqueta, color). «afil_espanola» = afiliación − afiliación extranjera.
  dato_grupo <- function(i, m) {
    if (i != "afil_espanola") return(dato(terr(), i, m))
    a <- dato(terr(), "afiliacion", m); e <- dato(terr(), "afil_extranjera", m)
    if (is.null(a) || is.null(e)) return(NULL)
    v <- a$valor - e$valor; va <- a$var_m_abs - e$var_m_abs
    list(valor = v, var_m_abs = va, var_m_pct = 100 * va / (v - va))
  }
  rosco_var <- function(grupos, titulo, sube_bien, mes_ext = FALSE, detalle = NULL) {
    m <- per()
    # Si el dato de extranjeros/as aún no está, el rosco usa su último mes y la variación queda pendiente
    pend <- mes_ext && is.null(dato(terr(), "afil_extranjera", m))
    mp <- if (pend) per_ext() else m
    d <- do.call(rbind, lapply(names(grupos), function(i) {
      r <- dato_grupo(i, mp); r2 <- if (pend) NULL else r
      data.frame(nom = grupos[[i]][1], col = grupos[[i]][2], corto = grupos[[i]][if (length(grupos[[i]]) > 2) 3 else 1], valor = if (is.null(r)) NA else r$valor,
                 v = if (is.null(r2)) NA else r2$var_m_abs, vp = if (is.null(r2)) NA else r2$var_m_pct)
    }))
    if (all(is.na(d$valor))) return(grafico_vacio())
    d$peso <- 100 * d$valor / sum(d$valor, na.rm = TRUE)
    yy <- factor(d$nom, levels = rev(d$nom))
    mov <- isTRUE(es_movil()); fs <- if (mov) 10 else 11
    # Título en dos niveles: lo que se mide; debajo, en gris, qué se muestra y el territorio y el mes
    que <- if (pend) paste0("Peso en ", etiqueta_mes(mp), " · variación de ", etiqueta_mes(m), " pendiente")
           else if (is.null(detalle)) "Peso y variación mensual (personas)"
           else paste0(if (mov) "Peso y var. mensual" else "Peso y variación mensual (personas)", " · ", detalle)
    gris <- function(t) paste0("<span style='font-size:", if (mov) 11.5 else 12.5, "px;color:#6B7780'>", t, "</span>")
    tit <- paste0("<b>", titulo, "</b><br>", gris(que), "<br>", gris(paste0(nombre_terr(terr()), " · ", etiqueta_mes(m))))
    # Tres zonas: rosco | nombres de los grupos | barras de variación
    p <- plot_ly() |>
      add_pie(labels = d$nom, values = d$valor, hole = 0.55, sort = FALSE, direction = "clockwise",
              marker = list(colors = d$col, line = list(color = "white", width = 2)),
              text = ifelse(d$peso >= 5, paste0(fmt_num(d$peso, 1), " %"), ""),
              textinfo = "text", textposition = "inside", insidetextorientation = "horizontal",
              textfont = list(size = fs, color = ifelse(d$col %in% c("#D3D9DE", "#8E99A3", "#EE9AA6"), "#141A1F", "white")),
              customdata = paste0(d$nom, ": ", fmt_num(d$valor), " personas · ", fmt_num(d$peso, 1), " % del total",
                                  ifelse(names(grupos) == "afil_espanola", "<br>(afiliación total menos extranjera)", "")),
              hovertemplate = "%{customdata}<extra></extra>", domain = list(x = c(0, if (mov) 0.27 else 0.3), y = c(0.02, 0.98)), showlegend = FALSE) |>
      add_trace(x = rep(1, nrow(d)), y = yy, xaxis = "x2", type = "scatter", mode = "text",
                text = paste0(if (mov) d$corto else d$nom, " <span style='color:", d$col, "'>\u25A0</span>  "),
                textposition = "middle left", textfont = list(size = if (mov) fs else fs + 1, color = "#3A4550"),
                customdata = paste0(d$nom, ": ", fmt_num(d$peso, 1), " % del total"),
                hovertemplate = "%{customdata}<extra></extra>", showlegend = FALSE)
    if (pend) {
      # Una sola nota, centrada en la zona de las barras
      p <- p |> add_trace(x = 0.5, y = 0.5, xaxis = "x3", yaxis = "y2", type = "scatter", mode = "text",
                          text = if (mov) paste0("Variación<br>de ", etiqueta_mes(m), "<br>pendiente") else
                                   paste0("Variación de ", etiqueta_mes(m), "<br>pendiente de publicar"),
                          textposition = "middle center", textfont = list(size = fs + 1, color = "#B7791F"),
                          hoverinfo = "skip", showlegend = FALSE)
      rx <- c(0, 4)
    } else {
      v <- d$v; bueno <- if (sube_bien) v >= 0 else v <= 0
      p <- p |> add_trace(y = yy, x = v, type = "bar", orientation = "h",
                          marker = list(color = ifelse(bueno, col_bueno, col_malo)),
                          text = ifelse(v >= 0, fmt_signo(v), ""), textposition = "outside", cliponaxis = FALSE,
                          textfont = list(size = fs),
                          customdata = paste0(d$nom, ": ", fmt_signo(v), " personas en el mes (", fmt_signo(d$vp, 1), " %)"),
                          hovertemplate = "%{customdata}<extra></extra>", showlegend = FALSE) |>
        add_trace(x = rep(0, sum(v < 0, na.rm = TRUE)), y = yy[which(v < 0)], type = "scatter", mode = "text",
                  text = paste0("  ", fmt_signo(v[which(v < 0)])), textposition = "middle right",
                  textfont = list(size = fs, color = "#444"), hoverinfo = "skip", showlegend = FALSE)
      r <- range(c(0, v), na.rm = TRUE); w <- diff(r); if (w == 0) w <- 1
      rx <- r + c(-0.05, 0.3) * w + c(0, if (r[2] <= 0) 0.4 * w else 0)
    }
    p |> maquetar(NULL) |>
      layout(title = list(text = tit, x = 0.01, xanchor = "left", font = list(size = if (mov) 13.5 else 15, color = "#1C2B33")),
             hovermode = "closest", margin = list(l = 4, r = 22, t = 90, b = 30),
             xaxis2 = list(domain = c(if (mov) 0.28 else 0.31, if (mov) 0.63 else 0.6), range = c(0, 1), visible = FALSE, fixedrange = TRUE),
             xaxis = list(domain = c(if (mov) 0.65 else 0.62, 1), title = "", tickformat = ",.0f", range = rx, zeroline = TRUE,
                          zerolinecolor = "#9AA5AE", showticklabels = !pend, showgrid = !pend, nticks = 4, tickangle = 0, automargin = FALSE,
                          tickfont = list(size = fs - 1)),
             xaxis3 = list(domain = c(if (mov) 0.65 else 0.62, 1), range = c(0, 1), visible = FALSE, fixedrange = TRUE),
             yaxis2 = list(domain = c(0, 1), range = c(0, 1), visible = FALSE, anchor = "x3", fixedrange = TRUE),
             # Rango fijo: los grupos quedan en el mismo sitio haya o no barras
             yaxis = list(title = "", showticklabels = FALSE, anchor = "x", categoryorder = "array", categoryarray = rev(d$nom),
                          range = c(-0.5, nrow(d) - 0.5)))
  }
  # Colores de los roscos: grafito para el grupo de referencia, rojo CCOO para el colectivo en foco, grises para el resto
  c_graf <- "#33404C"; c_rojo <- "#C8102E"; c_gris <- "#8E99A3"; c_claro <- "#D3D9DE"; c_rosa <- "#EE9AA6"
  g_sexo <- function(pre) setNames(list(c("Mujeres", c_rojo), c("Hombres", c_graf)), paste0(pre, c("_mujeres", "_hombres")))
  g_edad <- function(pre) setNames(list(c("Menores de 25", c_rojo), c("25 y más", c_graf)),
                                   paste0(pre, c("_menores25", "_25ymas")))
  output$g_res_sexo_afil <- cachea(renderPlotly(rosco_var(g_sexo("afil"), "Afiliación por sexo", TRUE)), "sa")
  output$g_res_sexo_paro <- cachea(renderPlotly(rosco_var(g_sexo("paro"), "Paro por sexo", FALSE)), "sp")
  output$g_res_edad_afil <- cachea(renderPlotly(rosco_var(g_edad("afil"), "Afiliación por edad", TRUE)), "ea")
  output$g_res_edad_paro <- cachea(renderPlotly(rosco_var(g_edad("paro"), "Paro por edad", FALSE)), "ep")
  output$g_res_nac_afil <- cachea(renderPlotly(rosco_var(
    list(afil_espanola = c("Españoles/as", c_graf), afil_extranjera = c("Extranjeros/as", c_rojo)),
    "Afiliación por nacionalidad", TRUE, mes_ext = TRUE)), "na")
  output$g_res_nac_paro <- cachea(renderPlotly(rosco_var(
    list(paro_espanoles = c("Españoles/as", c_graf), paro_extranjeros = c("Extranjeros/as", c_rojo)),
    "Paro por nacionalidad", FALSE)), "np")
  output$g_res_reg <- cachea(renderPlotly(rosco_var(
    list(afil_general = c("R. General", c_graf), afil_autonomos = c("Autónomos/as", c_rojo),
         afil_mar_carbon = c("Mar y carbón", c_gris)), "Afiliación por régimen", TRUE, detalle = "R. General incl. S.E.")), "rg")
  output$g_res_ctr <- cachea(renderPlotly(rosco_var(
    list(afil_ctr_indef_perm = c("Indef. permanentes", c_graf, "Indef. perm."), afil_ctr_fijo_disc = c("Fijos discontinuos", c_rosa, "Fijos disc."),
         afil_ctr_temporal = c("Temporales", c_rojo), afil_ctr_otros = c("Otros", c_claro)),
    "Afiliación por tipo de contrato", TRUE, detalle = "R. General sin S.E.")), "ct")

  # ── Altas y bajas por régimen (último mes publicado; va un mes por detrás) ─
  regs_ab <- c(general = "R. General", agrario = "S.E. Agrario", hogar = "S.E. Hogar", autonomos = "Autónomos/as")
  # Título en dos niveles: lo que se mide (negrita); debajo, en gris, qué se muestra y el territorio y el mes
  tit2 <- function(titulo, que, pie) {
    mov <- isTRUE(es_movil())
    gris <- function(t) paste0("<span style='font-size:", if (mov) 11.5 else 12.5, "px;color:#6B7780'>", t, "</span>")
    list(text = paste0("<b>", titulo, "</b><br>", gris(que), "<br>", gris(pie)),
         x = 0.01, xanchor = "left", font = list(size = if (mov) 13.5 else 15, color = "#1C2B33"))
  }
  tit_ab <- function(titulo, que, ma) {
    mov <- isTRUE(es_movil())
    gris <- function(t) paste0("<span style='font-size:", if (mov) 11.5 else 12.5, "px;color:#6B7780'>", t, "</span>")
    extra <- if (ma < per()) " · último mes publicado" else ""
    list(text = paste0("<b>", titulo, "</b><br>", gris(que), "<br>", gris(paste0(nombre_terr(terr()), " · ", etiqueta_mes(ma), extra))),
         x = 0.01, xanchor = "left", font = list(size = if (mov) 13.5 else 15, color = "#1C2B33"))
  }
  output$g_res_altas <- cachea(renderPlotly({
    ma <- mes_altas(terr(), per()); if (is.null(ma)) return(grafico_vacio("Sin datos de altas y bajas"))
    v <- function(t) vapply(names(regs_ab), function(r) { x <- dato(terr(), paste0(t, "_", r), ma); if (is.null(x)) NA_real_ else x$valor }, numeric(1))
    al <- v("altas"); ba <- v("bajas"); nm <- factor(regs_ab, levels = rev(regs_ab))
    mov <- isTRUE(es_movil())
    # En barras horizontales agrupadas la primera serie queda abajo: bajas primero para que las altas vayan encima
    plot_ly() |>
      add_trace(y = nm, x = ba, type = "bar", orientation = "h", name = "Bajas", marker = list(color = col_malo),
                text = fmt_num(ba), textposition = "outside", cliponaxis = FALSE, textfont = list(size = if (mov) 10 else 11),
                customdata = paste0(regs_ab, ": ", fmt_num(ba), " bajas"), hovertemplate = "%{customdata}<extra></extra>") |>
      add_trace(y = nm, x = al, type = "bar", orientation = "h", name = "Altas", marker = list(color = col_bueno),
                text = fmt_num(al), textposition = "outside", cliponaxis = FALSE, textfont = list(size = if (mov) 10 else 11),
                customdata = paste0(regs_ab, ": ", fmt_num(al), " altas"), hovertemplate = "%{customdata}<extra></extra>") |>
      maquetar(NULL) |>
      layout(title = tit_ab("Altas y bajas por régimen", if (mov) "Personas · R. General sin S.E." else "Movimientos en el mes (personas) · R. General sin S.E.", ma),
             barmode = "group", bargap = 0.25, hovermode = "closest", margin = list(t = 90, l = 10, r = 30, b = 30),
             xaxis = list(title = "", tickformat = ",.0f", range = c(0, max(c(al, ba), na.rm = TRUE) * 1.25), nticks = 4),
             yaxis = list(title = "", ticksuffix = "  ", automargin = TRUE),
             legend = list(orientation = "h", x = 0, y = -0.12, traceorder = "reversed"))
  }), "ab")
  output$g_res_saldo <- cachea(renderPlotly({
    ma <- mes_altas(terr(), per()); if (is.null(ma)) return(grafico_vacio("Sin datos de altas y bajas"))
    ma0 <- ma %m-% months(12)
    sal <- function(m0) vapply(names(regs_ab), function(r) {
      a <- dato(terr(), paste0("altas_", r), m0); b <- dato(terr(), paste0("bajas_", r), m0)
      if (is.null(a) || is.null(b)) NA_real_ else a$valor - b$valor }, numeric(1))
    s1 <- sal(ma); s0 <- sal(ma0); nm <- factor(regs_ab, levels = rev(regs_ab))
    mov <- isTRUE(es_movil()); fs <- if (mov) 10 else 11
    r <- range(c(0, s1, s0), na.rm = TRUE); w <- diff(r); if (w == 0) w <- 1
    p <- plot_ly() |>
      add_trace(y = nm, x = s0, type = "bar", orientation = "h", name = etiqueta_mes(ma0), marker = list(color = "#C9D0D6"),
                text = fmt_signo(s0), textposition = "outside", cliponaxis = FALSE, textfont = list(size = fs - 1, color = "#8A949C"),
                customdata = paste0(regs_ab, " · ", etiqueta_mes(ma0), ": ", fmt_signo(s0)), hovertemplate = "%{customdata}<extra></extra>") |>
      add_trace(y = nm, x = s1, type = "bar", orientation = "h", name = etiqueta_mes(ma),
                marker = list(color = ifelse(s1 >= 0, col_bueno, col_malo)),
                text = fmt_signo(s1), textposition = "outside", cliponaxis = FALSE, textfont = list(size = fs),
                customdata = paste0(regs_ab, " · ", etiqueta_mes(ma), ": ", fmt_signo(s1), " (altas menos bajas)"),
                hovertemplate = "%{customdata}<extra></extra>")
    p |> maquetar(NULL) |>
      layout(title = tit_ab("Saldo de altas y bajas por régimen", paste0("Altas menos bajas · en gris, ", etiqueta_mes(ma0)), ma), showlegend = FALSE,
             barmode = "group", bargap = 0.25, hovermode = "closest", margin = list(t = 90, l = 10, r = 30, b = 30),
             xaxis = list(title = "", tickformat = ",.0f", zeroline = TRUE, zerolinecolor = "#9AA5AE", nticks = 4,
                          range = r + c(-0.22, 0.25) * w),
             yaxis = list(title = "", ticksuffix = "  ", automargin = TRUE),
             legend = list(orientation = "h", x = 0, y = -0.12, traceorder = "reversed"))
  }), "sb")

  # ── Resumen por sectores: variación en personas ─────────────────
  # Mes de comparación sin mezclar CNAE: la mensual de enero de 2026 no existe y la interanual
  # de 2026 se calcula desde enero (primer mes con la CNAE-2025)
  base_cnae <- function(tp) {
    base <- if (tp == "m") per() %m-% months(1) else per() %m-% months(12)
    if (cnae_de(base) != cnae_de(per())) base <- if (tp == "m") per() else max(base, cambio_cnae)
    base
  }
  titulo_base <- function(tp, base, que) {
    if (base == per() %m-% months(if (tp == "m") 1 else 12)) paste0(que, " · ", txt_var(tp, "abs"), " · ", etiqueta_mes(per()))
    else paste0(que, " · desde ", mes_largo(base), " (personas) · ", etiqueta_mes(per()))
  }
  # Barras horizontales ordenadas; verde lo que es buena noticia y rojo lo que no
  # nombres y v en el orden en que se leen, de arriba abajo
  barras_rank <- function(nombres, v, titulo, sube_bien, que = NULL, pie = NULL) {
    nombres <- rev(nombres); v <- rev(v)   # plotly dibuja el primer nivel abajo
    bueno <- if (sube_bien) v >= 0 else v <= 0
    movil <- es_movil()
    etq <- if (movil) vapply(nombres, function(x) paste(strwrap(x, 22), collapse = "<br>"), "") else nombres
    plot_ly(y = factor(etq, levels = etq), x = v, type = "bar", orientation = "h",
            marker = list(color = ifelse(bueno, col_bueno, col_malo)),
            text = ifelse(v >= 0, fmt_signo(v), ""), textposition = "outside", cliponaxis = FALSE, textfont = list(size = 11),
            customdata = paste0(nombres, ": ", fmt_signo(v), " personas"), hovertemplate = "%{customdata}<extra></extra>") |>
      # Cifras de los negativos a la derecha del cero, para que no pisen el nombre
      add_trace(x = rep(0, sum(v < 0)), y = factor(etq[v < 0], levels = etq), type = "scatter", mode = "text",
                text = paste0("  ", fmt_signo(v[v < 0])), textposition = "middle right",
                textfont = list(size = 11, color = "#444"), hoverinfo = "skip", showlegend = FALSE, inherit = FALSE) |>
      maquetar(if (is.null(que)) titulo else NULL) |>
      layout(yaxis = list(title = "", tickfont = list(size = if (movil) 10 else 11.5)),
             xaxis = list(title = "", tickformat = ",.0f", zeroline = TRUE, zerolinecolor = "#9AA5AE", nticks = 4, tickangle = 0,
                          range = range(c(0, v)) + c(-0.05, 0.22) * diff(range(c(0, v))) +
                                  c(0, if (max(v) <= 0) 0.2 * diff(range(c(0, v))) else 0)),
             hovermode = "closest", showlegend = FALSE, margin = list(l = if (movil) 120 else 230, r = 30)) |>
      (\(p) if (is.null(que)) p else layout(p, title = tit2(titulo, que, pie), margin = list(t = 90)))()
  }
  # Afiliación: las secciones que más suben y las que más bajan (todos los regímenes)
  rank_secciones <- function(tp, n = 4) {
    base <- base_cnae(tp)
    if (base == per()) return(grafico_vacio(paste0("Sin variación por sección en ", mes_largo(per()),
                                                   ":<br>es el primer mes con la CNAE-2025 y no se compara con la CNAE-2009")))
    x <- sx(terr()); ag <- function(p) tapply(x$total[x$periodo == p], x$seccion[x$periodo == p], sum, na.rm = TRUE)
    a <- ag(per()); b <- ag(base)
    if (!length(a) || !length(b)) return(grafico_vacio("Sin datos por sección para este mes"))
    com <- intersect(names(a), names(b)); d <- a[com] - b[com]
    d <- d[is.finite(d)]
    # Hasta n que más suben y hasta n que más bajan; solo las que de verdad suben o bajan.
    # De mayor a menor variación (arriba las subidas, abajo las bajadas)
    su <- head(sort(d[d > 0], decreasing = TRUE), n); ba <- head(sort(d[d < 0]), n)
    sel <- sort(c(su, ba), decreasing = TRUE)
    if (!length(sel)) return(grafico_vacio("Ninguna sección varía este mes"))
    et <- etiquetas_secciones[etiquetas_secciones$cnae == cnae_de(per()), ]
    que <- if (!length(ba)) "Ninguna sección pierde afiliación este mes"
           else if (!length(su)) "Ninguna sección gana afiliación este mes"
           else if (isTRUE(es_movil())) "Las que más suben y más bajan (personas)"
           else paste0("Las que más suben y más bajan · ", txt_var(tp, "abs"))
    barras_rank(et$etiqueta_seccion[match(names(sel), et$seccion)], unname(sel), "Afiliación por sección de actividad", TRUE,
                que = que, pie = paste0(nombre_terr(terr()), " · ", etiqueta_mes(per()), " · todos los regímenes"))
  }
  # Paro: todos los sectores (por la actividad del último empleo) y quienes no tenían empleo anterior
  rank_sectores_paro <- function(tp) {
    base <- base_cnae(tp)
    if (base == per()) return(grafico_vacio(paste0("Sin variación por sector en ", mes_largo(per()),
                                                   ":<br>es el primer mes con la CNAE-2025 y no se compara con la CNAE-2009")))
    pt <- px(terr(), sectores$paro); a <- pt$valor[pt$periodo == per()][match(sectores$paro, pt$indicador[pt$periodo == per()])]
    b <- pt$valor[pt$periodo == base][match(sectores$paro, pt$indicador[pt$periodo == base])]
    v <- a - b; ok <- !is.na(v); if (!any(ok)) return(grafico_vacio())
    nom <- sectores$sector[ok]; v <- v[ok]
    # Todos los sectores, de mayor a menor variación (arriba lo que más sube, abajo lo que más baja)
    o <- order(v, decreasing = TRUE)
    barras_rank(nom[o], v[o], "Paro por sector", FALSE,
                que = if (isTRUE(es_movil())) "Última actividad · variación (personas)" else paste0("Sector de la última actividad · ", txt_var(tp, "abs")),
                pie = paste0(nombre_terr(terr()), " · ", etiqueta_mes(per())))
  }
  output$g_res_sec_m <- cachea(renderPlotly(rank_secciones("m")), "m")
  output$g_res_psec_m <- cachea(renderPlotly(rank_sectores_paro("m")), "m")

  # Dispersión: variación de la afiliación (eje x) frente a la del paro (eje y) de cada
  # comunidad (o provincia, en el análisis provincial). Abajo a la derecha, más empleo y
  # menos paro; arriba a la izquierda, lo contrario. Solo variaciones oficiales.
  nombre_corto <- function(x) {
    x <- sub("^Comunidad Foral de ", "", x); x <- sub("^Comunidad de ", "", x); x <- sub("^Región de ", "", x)
    x <- sub("^Comunitat Valenciana$", "C. Valenciana", x); x <- sub("^Castilla-La Mancha$", "C.-La Mancha", x)
    x <- sub("^Principado de ", "", x); x
  }
  dispersion_af_paro <- function(tp) {
    ds <- desg(); prov <- ds$des == "prov"   # las 52 provincias: el resto en gris claro
    cp <- paste0("var_", tp, "_pct"); ca <- paste0("var_", tp, "_abs")
    d <- px(c(ds$ids, ds$refs), c("afiliacion", "paro")) |> filter(periodo == per()) |>
      select(id, indicador, pct = all_of(cp), abs = all_of(ca)) |>
      tidyr::pivot_wider(names_from = indicador, values_from = c(pct, abs)) |>
      filter(!is.na(pct_afiliacion), !is.na(pct_paro))
    if (nrow(d) < 3) return(grafico_vacio(paste("Sin datos de", mes_largo(per()))))
    ccaa_sel <- ccaa_de(terr())
    d <- d |> mutate(
      nombre = nombre_terr(id),
      grupo = dplyr::case_when(id %in% ds$marcar ~ "sel", id %in% ds$refs ~ "es",
                               prov & territorios$padre[match(id, territorios$id)] %in% ccaa_sel ~ "suya", TRUE ~ "resto"),
      etiqueta = dplyr::case_when(grupo %in% c("sel", "es") ~ toupper(nombre_corto(nombre)),
                                  TRUE ~ nombre_corto(nombre)),
      txt = paste0("<b>", nombre, "</b><br>Afiliación: ", fmt_signo(pct_afiliacion, 1, " %"), " · ", fmt_signo(abs_afiliacion), " personas",
                   "<br>Paro: ", fmt_signo(pct_paro, 1, " %"), " · ", fmt_signo(abs_paro), " personas"))
    estilo <- list(sel = list("#141A1F", 13), es = list("#9E9E9E", 11), suya = list("#1F5A96", 9),
                   # Con las 52 provincias, el resto en gris claro si hay una comunidad que destacar
                   resto = list(if (prov && !is.na(ccaa_sel)) "#C9D3DC" else "#1F5A96", if (prov) 7 else 9))
    # Escala completa; para ver de cerca los territorios agrupados, zoom con el ratón o el dedo
    d <- d |> mutate(x = pct_afiliacion, y = pct_paro)
    rx <- range(c(0, d$x)); ry <- range(c(0, d$y))
    px <- diff(rx) * 0.12 + 0.05; py <- diff(ry) * 0.12 + 0.05
    rx <- rx + c(-px, px); ry <- ry + c(-py, py)
    movil <- es_movil()
    # Colocación de etiquetas sin solaparse: para cada punto (primero los destacados) se prueba
    # arriba, abajo, derecha e izquierda y se usa la primera posición libre (en coordenadas relativas)
    d$pos <- "top center"
    if (nrow(d)) {
      ux <- function(x) (x - rx[1]) / diff(rx); uy <- function(y) (y - ry[1]) / diff(ry)
      cw <- if (movil) 0.024 else 0.0165; h <- if (movil) 0.05 else 0.045; g0 <- 0.014
      caja <- function(x, y, w, pos) switch(pos,
        "top center"    = c(x - w / 2, x + w / 2, y + g0, y + g0 + h),
        "bottom center" = c(x - w / 2, x + w / 2, y - g0 - h, y - g0),
        "middle right"  = c(x + g0, x + g0 + w, y - h / 2, y + h / 2),
        "middle left"   = c(x - g0 - w, x - g0, y - h / 2, y + h / 2))
      choca <- function(a, b) a[1] < b[2] && b[1] < a[2] && a[3] < b[4] && b[3] < a[4]
      # Los puntos también son obstáculos
      puestas <- lapply(seq_len(nrow(d)), function(k) { x <- ux(d$x[k]); y <- uy(d$y[k]); c(x - 0.008, x + 0.008, y - 0.012, y + 0.012) })
      orden <- order(match(d$grupo, c("sel", "es", "suya", "resto")), -abs(d$y))
      for (k in orden) {
        x <- ux(d$x[k]); y <- uy(d$y[k]); w <- nchar(d$etiqueta[k]) * cw
        for (pos in c("top center", "bottom center", "middle right", "middle left")) {
          b <- caja(x, y, w, pos)
          propio <- c(x - 0.008, x + 0.008, y - 0.012, y + 0.012)
          otros <- Filter(function(q) !identical(q, propio), puestas)
          if (!any(vapply(otros, choca, logical(1), b = b)) && b[1] >= -0.02 && b[2] <= 1.02) { d$pos[k] <- pos; break }
        }
        puestas[[length(puestas) + 1]] <- caja(x, y, w, d$pos[k])
      }
    }
    p <- plot_ly()
    for (g in c("resto", "suya", "es", "sel")) {
      dd <- d[d$grupo == g, ]; if (!nrow(dd)) next
      p <- p |> add_trace(data = dd, x = ~x, y = ~y, type = "scatter", mode = "markers+text",
                          marker = list(color = estilo[[g]][[1]], size = estilo[[g]][[2]], line = list(color = "#fff", width = 1)),
                          text = ~etiqueta, textposition = dd$pos, cliponaxis = FALSE,
                          # Con las 52 provincias, nombres más pequeños y en gris (se leen mejor ampliando)
                          textfont = list(size = if (prov && g == "resto") (if (movil) 7.5 else 9) else if (movil) 9 else 10.5,
                                          color = if (g == "resto") "#7A858E" else "#141A1F"),
                          hovertext = ~txt, hoverinfo = "text", showlegend = FALSE)
    }
    zona <- function(x0, x1, y0, y1, col) list(type = "rect", xref = "x", yref = "y", x0 = x0, x1 = x1, y0 = y0, y1 = y1,
                                               fillcolor = col, line = list(width = 0), layer = "below")
    nota_esq <- function(x, y, xa, ya, t) list(x = x, y = y, xref = "paper", yref = "paper", xanchor = xa, yanchor = ya,
                                               showarrow = FALSE, text = t, font = list(size = if (movil) 9.5 else 11, color = "#6B7780"))
    ayuda <- if (movil) "Pellizca para ampliar · doble toque para volver" else "Rueda del ratón para ampliar · doble clic para volver"
    maquetar(p, NULL) |>
      layout(xaxis = list(title = "Afiliación", range = rx, tickformat = ",.1f", zeroline = TRUE,
                          zerolinecolor = "#9E9E9E", type = "linear"),
             yaxis = list(title = "Paro", range = ry, tickformat = ",.1f", zeroline = TRUE, zerolinecolor = "#9E9E9E"),
             # Cuadrantes extendidos más allá de la vista, para que sigan al moverse o ampliar
             shapes = list(zona(0, 1e3, -1e3, 0, "rgba(46,139,87,0.08)"), zona(-1e3, 0, 0, 1e3, "rgba(194,59,44,0.07)")),
             annotations = list(nota_esq(1, 0, "right", "bottom", "Más empleo, menos paro"),
                                nota_esq(0, 1, "left", "top", "Menos empleo, más paro")),
             title = tit2(paste0(sub("^v", "V", txt_var(tp)), " de afiliación y paro"), ayuda,
                          paste0(nombre_terr(terr()), " · ", etiqueta_mes(per()))),
             hovermode = "closest", margin = list(l = 60, r = 20, b = 55, t = 90)) |>
      (\(q) { q$x$permitir_zoom <- TRUE; q })()
  }

  # ── MAPAS Y RANKINGS DE CADA PESTAÑA ─────────────────────────────
  # Mapas y rankings según el tipo de análisis: nacional y autonómico → comunidades
  # autónomas (con España como referencia); provincial → mapa de todas las provincias
  # y ranking con las de la comunidad de la provincia elegida (y su total de referencia)
  srv_mapa <- function(id, per_f = per) {
    datos_m <- reactive({
      op <- opciones_mapa[[id]][[req(input[[paste0(id, "_ind")]])]]
      ds <- desg(); nivel <- ds$nivel; ind <- op[1]; med <- op[2]; ratio <- es_ratio(ind)
      col <- switch(med, v = "valor", a = if (ratio) "var_a_abs" else "var_a_pct", m = if (ratio) "var_m_abs" else "var_m_pct")
      d <- px(c(ds$ids, ds$refs), ind) |> filter(periodo == per_f()) |> transmute(id, v = .data[[col]])
      list(d = filter(d, id %in% ds$ids), refs_v = filter(d, id %in% ds$refs), es = d$v[d$id == "ES"][1], col = col,
           nivel = nivel, ds = ds, ind = ind, en_ranking = ds$ids, sufijo = if (col != "valor" && ratio) " pp" else " %",
           divergente = col != "valor", sentido = info_ind(ind)$sentido,
           titulo = paste0(input[[paste0(id, "_ind")]], if (ratio && col != "valor") " (pp)" else " (%)",
                           " · ", etiqueta_mes(per_f())))
    })
    output[[paste0("g_", id)]] <- renderPlotly({
      m <- datos_m()
      mapa_territorios(geo, m$nivel, m$d, sentido = m$sentido, divergente = m$divergente,
                       dec = 1, sufijo = m$sufijo, resaltar = m$ds$marcar, valor_es = m$es, titulo = m$titulo,
                       solo = if (!is.null(m$ds$ambito)) m$ds$ids)
    })
    output[[paste0("r_", id, "_ui")]] <- renderUI({
      m <- datos_m()
      plotlyOutput(paste0("r_", id), height = if (length(m$en_ranking) > 20) "980px" else "520px")
    })
    output[[paste0("r_", id)]] <- renderPlotly({
      m <- datos_m()
      ambito <- m$ds$ambito %||% "ES"
      # Los territorios del desglose y, en gris, las referencias (la comunidad y España)
      refs <- m$ds$refs
      d <- bind_rows(m$d, m$refs_v) |> filter(!is.na(v)) |>
        mutate(nombre = ifelse(id %in% refs, toupper(nombre_terr(id)), nombre_terr(id))) |> arrange(v)
      # Puesto del territorio destacado entre los del desglose (de mayor a menor)
      sel <- if (length(m$ds$marcar) == 1) m$ds$marcar else character()
      puesto <- if (length(sel) && sel %in% m$d$id) {
        todos <- m$d |> filter(!is.na(v)) |> arrange(desc(v))
        paste0(nombre_terr(sel), ": puesto ", match(sel, todos$id), " de ", nrow(todos), " ", m$ds$texto, " (de mayor a menor)")
      }
      if (!nrow(d)) return(grafico_vacio())
      # Mismos colores que el mapa; referencias (España, la comunidad) en gris y el
      # territorio elegido con borde negro
      esc <- escala_mapa(m$d$v, m$divergente, m$sentido)
      colores <- esc$pal(d$v)
      colores[d$id %in% refs] <- "#9E9E9E"
      bordes <- ifelse(d$id %in% m$ds$marcar, 2.5, 0)
      peq <- nrow(d) > 20
      plot_ly(d, x = ~v, y = ~factor(nombre, levels = nombre), type = "bar", orientation = "h",
              marker = list(color = colores, line = list(color = "#212121", width = bordes)),
              # Positivos: la cifra al final de la barra. Negativos: a la derecha del cero (ver
              # anotaciones), para que no pise el nombre del territorio
              text = ifelse(d$v >= 0, paste0(if (m$divergente) fmt_signo(d$v, 1) else fmt_num(d$v, 1), m$sufijo), ""),
              textposition = "outside",
              cliponaxis = FALSE, textfont = list(size = if (peq) 9 else 11),
              hovertemplate = paste0("%{y}: %{x:,.1f}", m$sufijo, "<extra></extra>")) |>
        maquetar(paste0(if (ambito == "ES") "Ranking" else paste("Ranking ·", nombre_terr(ambito)),
                        if (!is.null(puesto)) paste0("<br><span style='font-size:12px;color:#666'>", puesto, "</span>"))) |>
        # Cifras de los negativos: a la derecha del cero, como texto (no como anotaciones, que
        # plotly empaqueta mal cuando hay datos asociados al gráfico y el ranking daba error)
        add_trace(data = d[d$v < 0, ], x = 0, y = ~factor(nombre, levels = d$nombre), type = "scatter", mode = "text",
                  text = ~paste0("  ", fmt_signo(v, 1), m$sufijo), textposition = "middle right",
                  textfont = list(size = if (peq) 9 else 11, color = "#444"), hoverinfo = "skip", showlegend = FALSE,
                  inherit = FALSE) |>
        layout(yaxis = list(title = "", tickfont = list(size = if (peq) 9 else 11)),
               xaxis = list(title = "", tickformat = ",.1f", range = range(c(0, d$v)) + c(-0.05, if (es_movil()) 0.45 else 0.3) * diff(range(c(0, d$v))) +
                              c(0, if (max(d$v) <= 0) 0.25 * diff(range(c(0, d$v))) else 0),
                            nticks = if (es_movil()) 3 else NULL, tickangle = 0),
               hovermode = "closest", margin = list(l = 150, r = 60, t = if (!is.null(puesto)) 65 else 50))
    })
  }

  # ── AFILIACIÓN ───────────────────────────────────────────────────
  output$g_afil_sexo <- renderPlotly({
    dm <- s1(terr(), "afil_mujeres"); dh <- s1(terr(), "afil_hombres")
    if (!nrow(dm)) return(grafico_vacio())
    por_sexo(dm, dh, "Afiliación por sexo")
  })
  output$g_afil_peso_mujeres <- renderPlotly(lineas_tc("peso_mujeres_afil", "Peso de las mujeres en la afiliación (%)"))
  # Tabla por régimen y tipo de contrato (como en el informe de coyuntura)
  tabla_regimen <- function() {
    filas <- list(
      # indicador, nombre, nombre corto (móvil), ¿subapartado?
      list("afil_general",        "Régimen General (incl. S.E. Agrario y Hogar)", "R. General (con S.E.)", FALSE),
      list("afil_autonomos",      "Régimen Autónomos", "R. Autónomos", FALSE),
      list("afil_rg_sin_se",      "Régimen General (sin S.E. Agrario y Hogar)", "R. General (sin S.E.)", FALSE),
      list("afil_ctr_indef_perm", "Indefinidos permanentes", "Indef. permanentes", TRUE),
      list("afil_ctr_fijo_disc",  "Indefinidos fijos discontinuos", "Fijos discontinuos", TRUE),
      list("afil_ctr_temporal",   "Temporales", "Temporales", TRUE))
    celda_var <- function(abs, pct) {
      if (is.null(abs) || is.na(abs)) return(list(tags$td(class = "num", "–"), tags$td(class = "num", "–")))
      cls <- if (abs > 0) "num sube" else if (abs < 0) "num baja" else "num"
      list(tags$td(class = cls, fmt_signo(abs)), tags$td(class = cls, paste0(fmt_signo(pct, 1), "\u00a0%")))
    }
    cuerpo <- lapply(filas, function(f) {
      r <- dato(terr(), f[[1]], per())
      tags$tr(class = if (f[[4]]) "sub" else NULL,
              tags$td(class = "nom", tags$span(class = "largo", f[[2]]), tags$span(class = "corto", f[[3]])),
              tags$td(class = "num", if (is.null(r)) "–" else fmt_num(r$valor)),
              celda_var(r$var_m_abs, r$var_m_pct), celda_var(r$var_a_abs, r$var_a_pct))
    })
    tagList(
      tags$p(class = "t-tit", paste0("Afiliación media por régimen y tipo de contrato · ", nombre_terr(terr())),
             tags$span(class = "t-sub", etiqueta_mes(per()))),
      div(class = "tabla-reg-wrap", tags$table(class = "tabla-reg",
        tags$thead(
          tags$tr(tags$th(rowspan = 2, ""), tags$th(rowspan = 2, class = "num", "Afiliación media"),
                  tags$th(colspan = 2, class = "grupo", "Variación mensual"), tags$th(colspan = 2, class = "grupo", "Variación interanual")),
          tags$tr(tags$th(class = "num", "Personas"), tags$th(class = "num", "%"), tags$th(class = "num", "Personas"), tags$th(class = "num", "%"))),
        tags$tbody(cuerpo))))
  }
  output$t_afil_regimen <- renderUI(tabla_regimen())

  # Edad
  output$g_afil_edad <- renderPlotly(paneles_ind(c("afil_menores25", "afil_25_54", "afil_55ymas"),
                                                 c("Menores de 25 años", "De 25 a 54 años", "55 años y más"),
                                                 col_afil, ncol = 3, titulo = "Afiliación por edad"))
  output$g_afil_peso_jovenes <- renderPlotly(lineas_tc("peso_menores25_afil", "Peso de menores de 25 años en la afiliación (%)"))
  output$g_afil_peso_mayores <- renderPlotly(lineas_tc("peso_55ymas_afil", "Peso de 55 años y más en la afiliación (%)"))
  # Jornada parcial (Régimen General)
  output$g_afil_parcial <- renderPlotly(lineas_tc("peso_parcial_afil", "Jornada parcial (% del R. General con jornada)"))
  output$g_afil_parcial_sexo <- renderPlotly({
    dm <- s1(terr(), "peso_parcial_mujeres"); dh <- s1(terr(), "peso_parcial_hombres")
    if (!nrow(dm)) return(grafico_vacio())
    plot_ly() |> linea(dm, "Mujeres", "#8E44AD", dec = 1, sufijo = " %") |> linea(dh, "Hombres", "#16A085", dec = 1, sufijo = " %") |>
      maquetar(paste("Jornada parcial entre mujeres y entre hombres (%) ·", nombre_terr(terr())), fechas = dm$periodo, formato_y = ",.1f")
  })
  for (tp in c("m", "a")) local({
    tp <- tp
    output[[paste0("g_afil_parcial_", tp)]] <- renderPlotly(barras_var("afil_rg_parcial", tp, paste("Afiliación a jornada parcial ·", txt_var(tp))))
  })
  # Sistema Especial Agrario: activos e inactivos
  output$g_afil_sea <- renderPlotly(paneles_ind(c("afil_sea_activos", "afil_sea_inactivos"), c("Activos", "Inactivos"),
                                                "#16A085", titulo = "S.E. Agrario"))
  output$g_afil_peso_sea <- renderPlotly(lineas_tc("peso_inactivos_sea", "Inactivos en el S.E. Agrario (%)"))
  # Fijos discontinuos: nivel, peso sobre el Régimen General sin S.E. y variaciones
  output$g_afil_fd <- renderPlotly(nivel_tc("afil_ctr_fijo_disc", "Afiliación con contrato fijo discontinuo"))
  output$g_afil_peso_fd <- renderPlotly(lineas_tc("peso_fijo_disc_afil", "Fijos discontinuos (% del R. General sin S.E.)"))
  for (tp in c("m", "a")) local({
    tp <- tp
    output[[paste0("g_afil_fd_", tp)]] <- renderPlotly(barras_var("afil_ctr_fijo_disc", tp, paste("Fijos discontinuos ·", txt_var(tp))))
  })
  # Mensual (sufijo _m) a la izquierda e interanual a la derecha
  for (tp in c("m", "a")) local({
    tp <- tp; suf <- if (tp == "m") "_m" else ""; v <- list(per = tp, uni = "pct")
    output[[paste0("g_afil_var_grupos", suf)]] <- renderPlotly(barras_grupos(
      c(afiliacion = "Total", afil_mujeres = "Mujeres", afil_hombres = "Hombres", afil_menores25 = "Menores<br>de 25",
        afil_25_54 = "De 25<br>a 54", afil_55ymas = "55 años<br>y más", afil_extranjera = "Extranjeros/as"),
      titulo_grupos("Afiliación", v), tp))
    output[[paste0("g_afil_contrato", suf)]] <- renderPlotly(barras_grupos(
      c(afil_rg_sin_se = "R. General<br>sin S.E.", afil_ctr_indef_perm = "Indefinidos<br>permanentes",
        afil_ctr_fijo_disc = "Fijos<br>discontinuos", afil_ctr_temporal = "Temporales", afil_ctr_otros = "Otros"),
      titulo_grupos("Por tipo de contrato", v), tp))
    output[[paste0("g_paro_var_grupos", suf)]] <- renderPlotly(barras_grupos(
      c(paro = "Total", paro_mujeres = "Mujeres", paro_hombres = "Hombres", paro_menores25 = "Menores<br>de 25",
        paro_25ymas = "25 años<br>y más", paro_espanoles = "Nacionalidad<br>española", paro_extranjeros = "Nacionalidad<br>extranjera"),
      titulo_grupos("Paro registrado", v), tp))
    output[[paste0("g_sect_var", suf)]] <- renderPlotly(var_sectores(tp))
  })
  output$g_afil_peso_temporal <- renderPlotly(lineas_tc("peso_temporal_afil", "Afiliación temporal (% del R. General sin S.E.)"))

  # Afiliación total por sección: nunca se comparan meses con CNAE distinta
  output$g_afil_secciones <- renderPlotly({
    if (is.null(secciones) || !nrow(secciones)) return(grafico_vacio("Sin datos por sección"))
    v <- list(per = input$afil_sec_per %||% "m", uni = input$afil_sec_uni %||% "pct")
    regs <- switch(input$afil_sec_reg %||% "sin_se", todos = c("general", "se", "autonomos"), general = c("general", "se"),
                   sin_se = "general", autonomos = "autonomos")
    agrega <- function(p) sx(terr()) |> filter(periodo == p, regimen %in% regs) |>
      group_by(seccion) |> summarise(total = sum(total, na.rm = TRUE), .groups = "drop")
    d <- agrega(per())
    if (!nrow(d)) return(grafico_vacio("Sin datos por sección para este mes (desde 2012)"))
    base <- if (v$per == "m") per() %m-% months(1) else per() %m-% months(12)
    if (cnae_de(base) != cnae_de(per())) base <- if (v$per == "m") per() else max(base, cambio_cnae)
    if (base == per()) return(grafico_vacio(paste0("Sin variación por sección en ", mes_largo(per()),
                                                   ":<br>es el primer mes con la CNAE-2025 y no se compara con la CNAE-2009")))
    d <- d |> left_join(filter(etiquetas_secciones, cnae == cnae_de(per())) |> select(-cnae), by = "seccion") |>
      left_join(agrega(base) |> select(seccion, ant = total), by = "seccion") |>
      mutate(pct = 100 * (total / ant - 1), dif = total - ant, y = if (v$uni == "abs") dif else pct) |>
      filter(!is.na(y), is.finite(y), total > 0) |> arrange(y)
    movil <- es_movil()
    d$etq <- if (movil) vapply(d$etiqueta_seccion, function(x) paste(strwrap(x, 24), collapse = "<br>"), "") else d$etiqueta_seccion
    suf <- if (v$uni == "abs") "" else " %"
    desde <- if (base == per() %m-% months(if (v$per == "m") 1 else 12)) txt_var(v$per, v$uni) else
      paste0("variación desde ", mes_largo(base), if (v$uni == "abs") " (personas)" else " (%)")
    plot_ly(d, x = ~y, y = ~factor(etq, levels = etq), type = "bar", orientation = "h",
            marker = list(color = color_variacion(d$y, 1)),
            text = ifelse(d$y >= 0, paste0(fmt_signo(d$y, if (v$uni == "abs") 0 else 1), suf), ""), textposition = "outside",
            cliponaxis = FALSE, textfont = list(size = if (movil) 9.5 else 11),
            customdata = paste0(fmt_signo(d$pct, 1, " %"), " · ", fmt_signo(d$dif, 0), " personas<br>",
                                fmt_num(d$total), " personas afiliadas"),
            hovertemplate = "%{y}: %{customdata}<extra></extra>") |>
      add_trace(data = d[d$y < 0, ], x = 0, y = ~factor(etq, levels = d$etq), type = "scatter", mode = "text",
                text = ~paste0("  ", fmt_signo(y, if (v$uni == "abs") 0 else 1), suf), textposition = "middle right",
                textfont = list(size = if (movil) 9.5 else 11, color = "#444"), hoverinfo = "skip", showlegend = FALSE,
                inherit = FALSE) |>
      maquetar(paste0("Afiliación por sección · ", desde, " · ", nombre_terr(terr()), " · ", etiqueta_mes(per()))) |>
      layout(yaxis = list(title = "", tickfont = list(size = if (movil) 9 else 11)),
             xaxis = list(title = "", tickformat = if (v$uni == "abs") ",.0f" else ",.1f", zeroline = TRUE, zerolinecolor = "#9E9E9E",
                          range = range(c(0, d$y)) + c(-0.05, 0.3) * diff(range(c(0, d$y))) + c(0, if (max(d$y) <= 0) 0.25 * diff(range(c(0, d$y))) else 0),
                          nticks = if (movil) 4 else NULL),

             hovermode = "closest", margin = if (movil) list(l = 120, r = 45, b = 30) else list(l = 290, r = 70, b = 40))
  })

  # ── AFILIACIÓN EXTRANJERA ────────────────────────────────────────
  # Se publica a mitad de mes: su mes de referencia puede ir uno por detrás
  per_ext <- reactive({
    r <- dato_ult("ES", "afil_extranjera", per())
    if (is.null(r)) per() else r$periodo
  })
  # Series que aún no tienen el mes elegido (cada una se publica en una fecha)
  pendientes <- reactive({
    series <- c(afiliacion = "la afiliación", paro = "el paro registrado", afil_extranjera = "la afiliación extranjera",
                contratos = "los contratos", prestaciones = "las prestaciones")
    ult <- vapply(names(series), function(i) { r <- dato_ult("ES", i, per()); if (is.null(r)) NA_real_ else as.numeric(r$periodo) }, 0)
    ult <- as.Date(ult, origin = "1970-01-01")
    atras <- !is.na(ult) & ult < per()
    if (!any(atras)) return(NULL)
    data.frame(serie = series[atras], ultimo = ult[atras])
  })
  # Aviso concreto: qué serie falta (no «los datos de noviembre», que parece que falta todo)
  output$aviso_resumen <- renderUI({
    pd <- pendientes(); if (is.null(pd)) return(NULL)
    nombres <- c("la afiliación" = "Afiliación", "el paro registrado" = "Paro registrado",
                 "la afiliación extranjera" = "Afiliación extranjera", "los contratos" = "Contratos",
                 "las prestaciones" = "Prestaciones")
    series <- unname(nombres[pd$serie]); una <- nrow(pd) == 1
    tags$div(class = "aviso-linea", HTML(paste0(
      "⏳ Pendiente de publicar: <b>", tolower(paste(series, collapse = ", ")), "</b> de ", mes_largo(per()),
      " · se muestra ", paste(unique(vapply(pd$ultimo, mes_largo, "")), collapse = " y "))))
  })

  output$aviso_ext <- renderUI({
    if (per_ext() >= per()) return(NULL)
    tags$div(class = "alert alert-warning", style = "margin-bottom:12px; font-size:15px;",
             HTML(paste0("⏳ <b>La afiliación extranjera de ", mes_largo(per()), " aún no se ha publicado</b> ",
                         "(la Seguridad Social la publica hacia mitad de mes). Se muestran los datos de <b>",
                         mes_largo(per_ext()), "</b>.")))
  })

  output$kpi_ext_afil  <- renderUI(kpi("afil_extranjera", "earth-europe", "Afiliación extranjera"))
  output$kpi_ext_peso  <- renderUI(kpi("peso_extranjeros_afil", "percent", "Peso sobre la afiliación total"))
  output$kpi_ext_ue    <- renderUI(kpi("afil_ext_ue", "flag", "Unión Europea"))
  output$kpi_ext_no_ue <- renderUI(kpi("afil_ext_no_ue", "globe", "Fuera de la UE"))

  # Si el último dato es anterior al mes elegido, el eje llega hasta ese mes
  # y una franja lo marca como «sin publicar»
  # Franja del mes sin publicar de la afiliación extranjera (en todos los paneles si hay varios)
  marca_pendiente <- function(p) {
    if (per_ext() >= per()) return(p)
    pendientes <- seq(per_ext(), per(), by = "month")[-1]
    b <- plotly_build(p)
    xs <- unlist(lapply(b$x$data, function(t) as.character(t$x)))
    con_datos <- as.Date(unique(xs[grepl("^\\d{4}-\\d{2}-\\d{2}", xs)]))
    if (!length(con_datos)) return(p)
    ex <- eje_meses(c(con_datos, pendientes))
    rango <- c(format(min(con_datos) - 20), format(max(pendientes) + 20))
    # Franja centrada en el mes sin publicar (medio mes a cada lado), como una barra más
    ini <- format(min(pendientes) - 14); fin <- format(max(pendientes) + 14)
    ejes <- grep("^xaxis[0-9]*$", names(b$x$layout), value = TRUE); if (!length(ejes)) ejes <- "xaxis"
    formas <- b$x$layout$shapes %||% list(); notas <- b$x$layout$annotations %||% list()
    for (k in seq_along(ejes)) {
      e <- ejes[k]; n <- sub("xaxis", "", e)
      ax <- b$x$layout[[e]] %||% list()
      nuevo <- ex; if (!is.null(ax$nticks)) nuevo$nticks <- ax$nticks
      b$x$layout[[e]] <- utils::modifyList(ax, c(nuevo, list(range = rango)))
      xr <- paste0("x", n); yr <- paste((ax$anchor %||% paste0("y", n)), "domain")
      formas <- c(formas, list(list(type = "rect", xref = xr, yref = yr, x0 = ini, x1 = fin, y0 = 0, y1 = 1,
                                    fillcolor = "rgba(243,156,18,0.18)", line = list(color = "rgba(243,156,18,0.9)", dash = "dot"))))
      notas <- c(notas, list(list(x = format(max(pendientes)), y = 0.5, xref = xr, yref = yr, showarrow = FALSE,
                                  text = "⏳", font = list(size = if (es_movil()) 16 else 22))))
      if (k == 1 && length(ejes) == 1) notas <- c(notas, list(list(
        x = format(max(pendientes)), y = 1, xref = xr, yref = yr, yanchor = "bottom", xanchor = "right", showarrow = FALSE,
        text = paste0("<b>", tools::toTitleCase(mes_corto_ref(max(pendientes), per())), " sin publicar</b>"),
        font = list(color = "#B9770E", size = 12))))
    }
    b$x$layout$shapes <- formas; b$x$layout$annotations <- notas
    b$x$layout$margin$t <- max(b$x$layout$margin$t %||% 0, 60)
    b
  }
  output$g_ext_serie <- renderPlotly({
    nivel_tc("afil_extranjera", "Afiliación extranjera", "#16A085") |> marca_pendiente()
  })
  output$g_ext_va <- renderPlotly(barras_var("afil_extranjera", "a", "Afiliación extranjera · variación interanual (%)") |> marca_pendiente())
  output$g_ext_peso <- renderPlotly(lineas_tc("peso_extranjeros_afil", "Peso de la afiliación extranjera (%)") |> marca_pendiente())
  output$g_ext_peso_mujeres <- renderPlotly(lineas_tc("peso_mujeres_afil_ext", "Peso de las mujeres en la afiliación extranjera (%)") |> marca_pendiente())
  output$g_ext_origen <- renderPlotly(paneles_ind(c("afil_ext_ue", "afil_ext_no_ue"), c("Unión Europea", "Fuera de la UE"),
                                                  "#16A085", titulo = "Afiliación extranjera por origen") |> marca_pendiente())


  # Origen por sexo
  output$g_ext_ue_sexo <- renderPlotly({
    dm <- s1(terr(), "afil_ext_ue_mujeres"); dh <- s1(terr(), "afil_ext_ue_hombres")
    if (!nrow(dm)) return(grafico_vacio())
    por_sexo(dm, dh, "Unión Europea por sexo") |> marca_pendiente()
  })
  output$g_ext_no_ue_sexo <- renderPlotly({
    dm <- s1(terr(), "afil_ext_no_ue_mujeres"); dh <- s1(terr(), "afil_ext_no_ue_hombres")
    if (!nrow(dm)) return(grafico_vacio())
    por_sexo(dm, dh, "Fuera de la UE por sexo") |> marca_pendiente()
  })
  output$g_ext_peso_mujeres_origen <- renderPlotly({
    du <- s1(terr(), "peso_mujeres_ext_ue"); dn <- s1(terr(), "peso_mujeres_ext_no_ue")
    if (!nrow(du)) return(grafico_vacio())
    plot_ly() |> linea(du, "Unión Europea", "#1F5A96", dec = 1, sufijo = " %") |>
      linea(dn, "Fuera de la UE", "#16A085", dec = 1, sufijo = " %") |>
      maquetar(paste("Peso de las mujeres según origen (%) ·", nombre_terr(terr())), fechas = du$periodo, formato_y = ",.1f") |>
      marca_pendiente()
  })
  # Autónomos/as
  output$g_ext_autonomos <- renderPlotly(nivel_tc("afil_ext_autonomos", "Autónomos/as extranjeros/as", "#16A085") |> marca_pendiente())
  output$g_ext_peso_autonomos <- renderPlotly(lineas_tc("peso_ext_autonomos", "Peso de las personas extranjeras entre autónomos/as (%)") |> marca_pendiente())

  # Secciones de actividad
  output$g_ext_secciones <- renderPlotly({
    if (is.null(secciones) || !nrow(secciones)) return(grafico_vacio("Sin datos por sección"))
    regs <- switch(input$sec_reg, todos = c("general", "se", "autonomos"), general = c("general", "se"), input$sec_reg)
    agrega <- function(p) sx(terr()) |> filter(periodo == p, regimen %in% regs) |>
      group_by(seccion) |> summarise(extranjera = sum(extranjera, na.rm = TRUE), total = sum(total, na.rm = TRUE), .groups = "drop")
    d <- agrega(per_ext())
    if (!nrow(d) || all(d$extranjera == 0)) return(grafico_vacio("Sin datos por sección para este mes (desde 2012)"))
    # Base de la variación: hace un año si la CNAE es la misma; si no, el primer
    # mes de la CNAE vigente (enero de 2026). Nunca se mezclan clasificaciones.
    base <- per_ext() %m-% months(12)
    if (cnae_de(base) != cnae_de(per_ext())) base <- max(base, cambio_cnae)
    d <- d |> left_join(filter(etiquetas_secciones, cnae == cnae_de(per_ext())) |> select(-cnae), by = "seccion") |>
      left_join(agrega(base) |> select(seccion, ext_ant = extranjera), by = "seccion") |>
      mutate(peso = 100 * extranjera / total,
             var_a = if (base < per_ext()) 100 * (extranjera / ext_ant - 1) else NA_real_,
             var_abs = if (base < per_ext()) extranjera - ext_ant else NA_real_) |>
      filter(extranjera > 0)
    vista <- input$sec_vista
    sub <- paste0(nombre_terr(terr()), " · ", etiqueta_mes(per_ext()))

    # Reparto: qué parte de toda la afiliación extranjera está en cada sección (suma 100 %)
    d <- d |> mutate(reparto = 100 * extranjera / sum(extranjera, na.rm = TRUE))
    col <- switch(vista, "Personas afiliadas" = "extranjera", "Peso en la sección (%)" = "peso", "Variación interanual (%)" = "var_a",
                  "Variación interanual (personas)" = "var_abs", "Reparto entre secciones (%)" = "reparto")
    suf <- if (col %in% c("extranjera", "var_abs")) "" else " %"; dec <- if (suf == "") 0 else 1
    d <- d |> filter(!is.na(.data[[col]]), is.finite(.data[[col]])) |> arrange(.data[[col]])
    colores <- if (col %in% c("var_a", "var_abs")) color_variacion(d[[col]], 1) else rep(if (col %in% c("peso", "reparto")) "#16A085" else "#1F5A96", nrow(d))
    es_var <- col %in% c("var_a", "var_abs")
    titulo <- switch(col, extranjera = "Personas extranjeras afiliadas por sección",
                     reparto = "Reparto de la afiliación extranjera entre secciones (% del total)",
                     var_abs = if (base == per_ext() %m-% months(12)) "Variación interanual de la afiliación extranjera por sección (personas)"
                               else paste0("Variación desde ", mes_largo(base), " de la afiliación extranjera por sección (personas)"),
                     peso = "Peso de las personas extranjeras en cada sección (%)",
                     var_a = if (base == per_ext() %m-% months(12)) "Variación interanual de la afiliación extranjera por sección (%)"
                             else paste0("Variación desde ", mes_largo(base), " de la afiliación extranjera por sección (%)"))
    if (es_var && !nrow(d)) return(grafico_vacio(paste0(
      "Sin variación por sección en ", mes_largo(per_ext()), ": es el primer mes con la CNAE-2025 y no se compara con la CNAE-2009")))
    aviso_cnae <- list(list(
      text = paste0("Secciones según la ", cnae_de(per_ext()),
                    if (es_var && base != per_ext() %m-% months(12))
                      ". No se compara con 2025, que usa la CNAE-2009: la variación se mide desde el primer mes con la CNAE-2025."),
      x = 0, xref = "paper", xanchor = "left", y = -0.08, yref = "paper", showarrow = FALSE,
      font = list(size = 12, color = "#666")))
    movil <- es_movil()
    # En móvil, los nombres largos de sección en dos líneas
    d$etq <- if (movil) vapply(d$etiqueta_seccion, function(x) paste(strwrap(x, 24), collapse = "<br>"), "") else d$etiqueta_seccion
    plot_ly(d, x = d[[col]], y = ~factor(etq, levels = etq), type = "bar", orientation = "h",
            marker = list(color = colores),
            text = if (es_var) fmt_signo(d[[col]], dec, suf) else paste0(fmt_num(d[[col]], dec), suf), textposition = "outside",
            cliponaxis = FALSE, textfont = list(size = if (movil) 9.5 else 12),
            customdata = paste0(if (es_var) paste0(fmt_signo(d$var_a, 1, " %"), " · ", fmt_signo(d$var_abs, 0), " personas<br>") else "",
                                fmt_num(d$extranjera), " de ", fmt_num(d$total), " personas afiliadas"),
            hovertemplate = paste0("%{y}: ", if (es_var) "" else paste0("%{x:,.", dec, "f}", suf, "<br>"), "%{customdata}<extra></extra>")) |>
      maquetar(paste(titulo, "·", sub)) |>
      layout(yaxis = list(title = "", tickfont = list(size = if (movil) 9 else 12)),
             xaxis = list(title = "", tickformat = if (dec == 0 && !grepl("%", suf)) ",.0f" else ",.1f",
                          nticks = if (movil) 4 else NULL, tickfont = list(size = if (movil) 9.5 else 12)),
             hovermode = "closest", margin = if (movil) list(l = 120, r = 45, b = 70) else list(l = 260, r = 70, b = 60),
             annotations = aviso_cnae)
  })

  # ── PERFIL DEL PARO ──────────────────────────────────────────────
  output$g_paro_sexo <- renderPlotly({
    dm <- s1(terr(), "paro_mujeres"); dh <- s1(terr(), "paro_hombres")
    if (!nrow(dm)) return(grafico_vacio())
    por_sexo(dm, dh, "Paro registrado por sexo")
  })
  output$g_paro_peso_mujeres <- renderPlotly(lineas_tc("peso_mujeres_paro", "Peso de las mujeres en el paro (%)"))
  output$g_paro_edad <- renderPlotly(paneles_ind(c("paro_menores25", "paro_25ymas"), c("Menores de 25 años", "25 años y más"),
                                                 col_paro, titulo = "Paro registrado por edad"))
  output$g_paro_peso_menores <- renderPlotly(lineas_tc("peso_menores25_paro", "Peso de menores de 25 años en el paro (%)"))
  output$g_paro_nac <- renderPlotly(paneles_ind(c("paro_espanoles", "paro_extranjeros"), c("Españoles/as", "Extranjeros/as"),
                                                col_paro, titulo = "Paro registrado por nacionalidad"))
  output$g_paro_peso_ext <- renderPlotly(lineas_tc("peso_extranjeros_paro", "Peso de extranjeros/as en el paro (%)"))
  output$origen_ui <- renderUI({
    if (startsWith(terr(), "PR")) return(tags$div(
      style = "padding:14px 16px; background:#F5F5F5; border-left:4px solid #9E9E9E; color:#555; font-size:14px;",
      tags$b("Paro extranjero por zona de origen: "),
      "el SEPE no lo publica por provincia, solo por comunidad autónoma y para España. ",
      "Para verlo, elige el análisis autonómico o nacional."))
    plotlyOutput("g_paro_origen", height = "300px")
  })
  output$g_paro_origen <- renderPlotly({
    # Solo se publica por comunidad autónoma: en una provincia no se muestra ningún dato
    if (startsWith(terr(), "PR")) return(grafico_vacio(paste0(
      "El SEPE no publica el paro extranjero por zona de origen por provincia,<br>solo por comunidad autónoma. ",
      "Para verlo, elige el análisis autonómico o nacional.")))
    paneles_ind(c("paro_ext_comunitario", "paro_ext_extracomunitario"),
                if (es_movil()) c("Comunitario", "Extracomunitario") else c("País comunitario", "País extracomunitario"),
                col_paro, id = terr(), titulo = "Paro extranjero por zona de origen")
  })

  # ── SECTORES ─────────────────────────────────────────────────────
  sectores <- tibble::tibble(
    sector = c("Agricultura", "Industria", "Construcción", "Servicios", "Sin empleo anterior"),
    afil   = c("afil_sector_agricultura", "afil_sector_industria", "afil_sector_construccion", "afil_sector_servicios", NA),
    paro   = c("paro_agricultura", "paro_industria", "paro_construccion", "paro_servicios", "paro_sin_empleo")
  )
  var_sectores <- function(tp) {
    vs <- list(per = tp, uni = "pct")
    base <- if (vs$per == "m") per() %m-% months(1) else per() %m-% months(12)
    if (cnae_de(base) != cnae_de(per())) base <- if (vs$per == "m") per() else max(base, cambio_cnae)
    if (base == per()) return(grafico_vacio(paste0("Sin variación por sector en ", mes_largo(per()),
                                                   ":<br>es el primer mes con la CNAE-2025 y no se compara con la CNAE-2009")))
    pt <- px(terr()); d0 <- filter(pt, periodo == base); d <- filter(pt, periodo == per())
    v <- function(inds, abs = FALSE) { a <- d$valor[match(inds, d$indicador)]; b <- d0$valor[match(inds, d0$indicador)]
      if (abs) a - b else 100 * (a / b - 1) }
    s <- sectores |> mutate(v_afil = v(afil), v_paro = v(paro), a_afil = v(afil, TRUE), a_paro = v(paro, TRUE))
    if (all(is.na(c(s$v_afil, s$v_paro)))) return(grafico_vacio())
    titulo_var <- if (base == per() %m-% months(if (vs$per == "m") 1 else 12)) paste0("Por sector · ", txt_var(vs$per, vs$uni), " · ") else
      paste0("Por sector · variación desde ", mes_largo(base), " (CNAE-2025)", if (vs$uni == "abs") " (personas)" else " (%)", " · ")
    barras_categorias(s$sector, list(list(nombre = "Afiliación", v = s$v_afil, abs = s$a_afil, color = col_afil),
                                     list(nombre = "Paro registrado", v = s$v_paro, abs = s$a_paro, color = col_paro)),
                      paste0(titulo_var, etiqueta_mes(per())))
  }
  # Reparto por sector (% del total) del paro y de la afiliación, territorio y comparación
  reparto_sector <- function(inds, cats, total = NULL, titulo, color) {
    d <- px(ids_tc(), c(inds, total)) |> filter(periodo == per())
    if (!nrow(d)) return(grafico_vacio())
    tot <- if (!is.null(total)) d |> filter(indicador == total) |> select(id, total = valor) else
      d |> filter(indicador %in% inds) |> group_by(id) |> summarise(total = sum(valor), .groups = "drop")
    d <- d |> filter(indicador %in% inds) |> left_join(tot, by = "id") |>
      mutate(cuota = 100 * valor / total, sector = cats[match(indicador, inds)])
    p <- plot_ly()
    for (i in ids_tc()) {
      dd <- d |> filter(id == i)
      p <- p |> add_bars(data = dd, y = ~factor(sector, levels = rev(cats)), x = ~cuota, orientation = "h",
                         name = nombre_terr(i), marker = list(color = if (i == terr()) color else "#BDBDBD"),
                         text = paste0(fmt_num(dd$cuota, 1), " %"), textposition = "outside", cliponaxis = FALSE,
                         customdata = paste0(fmt_num(dd$cuota, 1), " % · ", fmt_num(dd$valor), " personas"),
                         hovertemplate = paste0(nombre_terr(i), ": %{customdata}<extra></extra>"))
    }
    maquetar(p, titulo) |>
      layout(barmode = "group", yaxis = list(title = ""), xaxis = list(title = "", tickformat = ",.0f"),
             hovermode = "closest", margin = list(l = 130, r = 50), legend = list(orientation = "h", x = 0, y = -0.12))
  }
  output$g_sect_cuota_afil <- renderPlotly(reparto_sector(na.omit(sectores$afil), sectores$sector[1:4], NULL,
                                                          "Reparto de la afiliación por sector (%)", col_afil))
  output$g_sect_cuota <- renderPlotly(reparto_sector(sectores$paro, sectores$sector, "paro",
                                                     "Reparto del paro por sector (%)", col_paro))
  output$g_sect_paro <- renderPlotly(paneles_ind(sectores$paro, sectores$sector, col_paro, ncol = 3,
                                                 titulo = "Paro registrado por sector") |> marca_cnae())
  output$g_sect_afil <- renderPlotly(paneles_ind(na.omit(sectores$afil), sectores$sector[1:4], col_afil, ncol = 2,
                                                 titulo = "Afiliación por sector") |> marca_cnae())

  # ── CONTRATOS ────────────────────────────────────────────────────
  output$kpi_contr_total <- renderUI(kpi("contratos", "file-signature", "Contratos registrados"))
  output$kpi_contr_indef <- renderUI(kpi("contratos_indefinidos", "file-contract",
                                               extra = extra_pct("peso_indefinidos", "Sobre el total: ")))
  output$kpi_contr_temp  <- renderUI(kpi("contratos_temporales", "file-lines",
                                               extra = extra_pct("temporalidad", "Sobre el total: ")))
  output$g_contratos <- renderPlotly({
    di <- s1(terr(), "contratos_indefinidos"); dt <- s1(terr(), "contratos_temporales")
    if (!nrow(di)) return(grafico_vacio())
    plot_ly() |> barras(di, "Indefinidos", "#2CA25F") |> barras(dt, "Temporales", "#FD8D3C") |>
      maquetar(paste("Contratos registrados ·", nombre_terr(terr())), fechas = di$periodo) |>
      layout(barmode = "stack")
  })
  output$g_peso_indef <- renderPlotly(lineas_tc("peso_indefinidos", "Contratos indefinidos sobre el total (%)"))

  # ── PRESTACIONES ─────────────────────────────────────────────────
  tipos_prest <- c(prest_contributiva = "Contributiva", prest_subsidio = "Subsidio",
                   prest_rai = "RAI", prest_agraria = "Subsidio agrario")
  col_prest <- c("#1F5A96", "#6BAED6", "#F39C12", "#90C057")
  kpi_prest <- function(ind, etiqueta, icono) kpi(ind, icono, etiqueta)
  output$kpi_prest_total <- renderUI(kpi_prest("prestaciones", "Total personas beneficiarias", "hand-holding-heart"))
  output$kpi_prest_contr <- renderUI(kpi_prest("prest_contributiva", "Contributiva", "coins"))
  output$kpi_prest_subs  <- renderUI(kpi_prest("prest_subsidio", "Subsidio", "hand-holding-dollar"))
  output$kpi_prest_rai   <- renderUI(kpi_prest("prest_rai", "RAI", "life-ring"))
  output$kpi_prest_agr   <- renderUI(kpi_prest("prest_agraria", "Subsidio agrario", "wheat-awn"))

  output$g_prest_estructura <- renderPlotly({
    d <- serie_v(terr(), c(names(tipos_prest), "prestaciones"))
    if (!nrow(d)) return(grafico_vacio())
    tot <- d |> filter(indicador == "prestaciones") |> select(periodo, total = valor)
    d <- d |> filter(indicador != "prestaciones") |> left_join(tot, by = "periodo") |> mutate(y = 100 * valor / total)
    p <- plot_ly()
    for (k in seq_along(tipos_prest)) {
      p <- p |> barras(d |> filter(indicador == names(tipos_prest)[k]) |> select(periodo, y),
                       tipos_prest[k], col_prest[k], dec = 1, sufijo = " %")
    }
    maquetar(p, "Reparto por tipo de prestación (% del total)", fechas = d$periodo, eje_y = "%") |>
      layout(barmode = "stack", yaxis = list(range = c(0, 100)))
  })
  output$g_prest_cobertura <- renderPlotly(nivel_tc("prestaciones", "Total de personas beneficiarias", "#1F5A96"))
  output$g_prest_paneles <- renderPlotly(paneles_ind(names(tipos_prest), unname(tipos_prest), "#1F5A96", ncol = 2,
                                                     titulo = "Personas beneficiarias por tipo de prestación"))


  srv_mapa("map_afil"); srv_mapa("map_ext", per_f = per_ext); srv_mapa("map_paro")
  srv_mapa("map_con");  srv_mapa("map_pre")
}

shinyApp(ui, server)
