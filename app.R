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
  library(shinydashboard)
  library(plotly)
  library(dplyr)
  library(tidyr)
  library(lubridate)
  library(DT)
})

for (f in c("R/territorios.R", "R/panel.R", "R/utils_app.R", "R/actualizacion.R")) source(f, encoding = "UTF-8")

ruta_panel <- Sys.getenv("PANEL_RDS", "data/panel.rds")
autoactualizar <- Sys.getenv("AUTOACTUALIZAR", "si") == "si"

# Sin ningún dato no hay nada que enseñar: la primera vez se descarga todo
# antes de arrancar (tarda unos minutos). Lo normal es subir data/panel.rds.
if (!file.exists(ruta_panel)) {
  message("No hay datos todavía. Descargando todo desde TGSS y SEPE (tarda unos minutos)…")
  tryCatch(actualizar_panel(ruta_panel),
           error = function(e) message("✖ No se pudo descargar: ", conditionMessage(e)))
  if (!file.exists(ruta_panel)) stop("No hay datos y la descarga ha fallado. Revisa los mensajes del log.")
}

# Con datos ya disponibles, la búsqueda de meses nuevos va en segundo plano
proceso_bg <- if (autoactualizar) tryCatch(lanzar_actualizacion_bg(ruta_panel),
                                           error = function(e) { message("✖ ", conditionMessage(e)); NULL })
bg_resultado_mostrado <- FALSE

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
  datos <<- readRDS(ruta_panel)
  panel <<- datos$panel
  invisible(datos)
}
periodos_disponibles <- function() {
  p <- panel |>
    filter(id == "ES", indicador %in% c("afiliacion", "paro")) |>
    distinct(periodo) |>
    arrange(desc(periodo)) |>
    pull(periodo)
  setNames(as.character(p), mes_largo(p))
}

cargar_datos()
opciones_periodo <- periodos_disponibles()

hay_captura <- requireNamespace("shinyscreenshot", quietly = TRUE)
hay_logo    <- file.exists("www/logo_ccoo.jpg")

# Acceso rápido a un dato concreto
dato <- function(id, ind, per) {
  r <- panel[panel$id == id & panel$indicador == ind & panel$periodo == per, ]
  if (nrow(r)) r[1, ] else NULL
}

serie <- function(ids, inds, desde, hasta) {
  panel |>
    filter(id %in% ids, indicador %in% inds, periodo >= desde, periodo <= hasta)
}

# ══════════════════════════════════════════════════════════════════════
#  UI
# ══════════════════════════════════════════════════════════════════════

caja <- function(..., titulo = NULL, ancho = 12, alto = NULL) {
  box(width = ancho, title = titulo, solidHeader = FALSE, status = "danger", ...)
}

ui <- dashboardPage(
  skin = "red",
  do.call(dashboardHeader, c(
    list(title = "Empleo y paro", titleWidth = 260),
    if (hay_captura) list(tags$li(class = "dropdown",
                                  actionButton("btn_captura", "Descargar captura", icon = icon("camera"),
                                               class = "btn-danger", style = "margin:8px 10px 0 0;")))
  )),

  dashboardSidebar(
    width = 260,
    sidebarMenu(
      id = "tabs",
      selectInput("periodo", "Mes de referencia:", choices = opciones_periodo,
                  selected = opciones_periodo[1]),
      selectizeInput("territorio", "Territorio:", choices = opciones_territorio(), selected = "CA07"),
      selectizeInput("comparacion", "Comparar con:", choices = opciones_territorio(), selected = "ES"),
      selectInput("ventana", "Periodo a mostrar:",
                  choices = c("13 meses" = 13, "25 meses" = 25, "37 meses" = 37, "Toda la serie" = 999),
                  selected = 25),
      menuItem("Resumen",               tabName = "resumen",     icon = icon("gauge")),
      menuItem("Evolución",             tabName = "evolucion",   icon = icon("chart-line")),
      menuItem("Territorios",           tabName = "territorios", icon = icon("map")),
      menuItem("Sectores",              tabName = "sectores",    icon = icon("industry")),
      menuItem("Perfil del paro",       tabName = "perfil",      icon = icon("users")),
      menuItem("Contratos y flujos",    tabName = "flujos",      icon = icon("file-contract")),
      menuItem("Comparativa",           tabName = "comparativa", icon = icon("code-compare")),
      menuItem("Datos y notas",         tabName = "datos",       icon = icon("table"))
    ),
    tags$div(style = "padding:15px; font-size:12px; color:#ccc;",
             "Fuentes: TGSS (afiliación media, altas y bajas) y SEPE (paro registrado, contratos y prestaciones).",
             tags$br(), tags$br(),
             uiOutput("fecha_datos", inline = TRUE))
  ),

  dashboardBody(
    tags$head(tags$style(HTML("
      .content-wrapper { background:#fff; }
      .small-box h3 { font-size: clamp(22px, 1.6vw + 10px, 34px); }
      .small-box p  { font-size: 13px; line-height: 1.35; }
      .lectura p    { font-size: 15.5px; line-height: 1.6; margin-bottom: 10px; }
      .nota         { color:#666; font-size:12.5px; }
      .titulo-app   { font-size: 22px; font-weight: 700; margin: 0 0 12px 0; position: relative; min-height: 48px; }
    "))),
    tags$div(
      id = "cuerpo_app", style = "padding: 10px 15px; background:#fff;",
      uiOutput("aviso_actualizacion"),
      uiOutput("titulo"),
      tabItems(

        # ── RESUMEN ──────────────────────────────────────────────────
        tabItem("resumen",
          fluidRow(
            valueBoxOutput("kpi_afil", width = 3),
            valueBoxOutput("kpi_paro", width = 3),
            valueBoxOutput("kpi_tasa", width = 3),
            valueBoxOutput("kpi_contratos", width = 3)
          ),
          fluidRow(
            valueBoxOutput("kpi_ext", width = 4),
            valueBoxOutput("kpi_saldo", width = 4),
            valueBoxOutput("kpi_prest", width = 4)
          ),
          fluidRow(caja(titulo = "Lectura del mes", div(class = "lectura", uiOutput("lectura")))),
          fluidRow(caja(plotlyOutput("g_resumen_niveles", height = "380px"))),
          fluidRow(
            caja(ancho = 6, plotlyOutput("g_resumen_var_afil", height = "320px")),
            caja(ancho = 6, plotlyOutput("g_resumen_var_paro", height = "320px"))
          )
        ),

        # ── EVOLUCIÓN ────────────────────────────────────────────────
        tabItem("evolucion",
          fluidRow(
            column(5, selectizeInput("evo_ind", "Indicadores:", choices = opciones_indicadores(),
                                     selected = c("afiliacion", "paro"), multiple = TRUE,
                                     options = list(maxItems = 6))),
            column(4, radioButtons("evo_tr", "Mostrar como:",
                                   choices = c("Nivel", "Índice (primer mes = 100)", "Variación interanual",
                                               "Variación mensual", "Media móvil 12 meses"),
                                   selected = "Nivel")),
            column(3, checkboxInput("evo_comp", "Incluir territorio de comparación", TRUE))
          ),
          fluidRow(caja(uiOutput("evo_ui"))),
          fluidRow(column(12, p(class = "nota",
            "En «Nivel» y «Media móvil» la comparación solo se dibuja para tasas y porcentajes, ",
            "porque los volúmenes de territorios distintos no son comparables en el mismo eje. ",
            "Usa el índice o las variaciones para comparar dinámicas.")))
        ),

        # ── TERRITORIOS ──────────────────────────────────────────────
        tabItem("territorios",
          fluidRow(
            column(3, radioButtons("ter_nivel", "Nivel:", c("Comunidades autónomas", "Provincias"))),
            column(3, checkboxInput("ter_solo_ccaa", "Solo provincias de la comunidad del territorio elegido", TRUE)),
            column(3, selectInput("ter_ind", "Indicador del ranking:", choices = opciones_indicadores(),
                                  selected = "afiliacion")),
            column(3, selectInput("ter_met", "Medida:",
                                  choices = c("Variación interanual (%)", "Variación mensual (%)",
                                              "Variación interanual (absoluta)", "Nivel"),
                                  selected = "Variación interanual (%)"))
          ),
          fluidRow(
            caja(ancho = 6, plotlyOutput("g_ranking", height = "620px")),
            caja(ancho = 6, plotlyOutput("g_dispersion", height = "620px"))
          ),
          fluidRow(column(12, p(class = "nota",
            "Dispersión: cada punto es un territorio. Abajo a la derecha, crece la afiliación y baja el paro. ",
            "Las líneas discontinuas marcan el dato de España.")))
        ),

        # ── SECTORES ─────────────────────────────────────────────────
        tabItem("sectores",
          fluidRow(caja(plotlyOutput("g_sect_var", height = "380px"))),
          fluidRow(
            caja(ancho = 6, plotlyOutput("g_sect_paro", height = "360px")),
            caja(ancho = 6, plotlyOutput("g_sect_afil", height = "360px"))
          ),
          fluidRow(column(12, p(class = "nota",
            "La afiliación por sector corresponde al Régimen General (tabla de actividad de la TGSS), ",
            "por lo que no suma la afiliación total. El paro por sector es el del último empleo.")))
        ),

        # ── PERFIL DEL PARO ──────────────────────────────────────────
        tabItem("perfil",
          fluidRow(
            caja(ancho = 6, plotlyOutput("g_perfil_sexo", height = "340px")),
            caja(ancho = 6, plotlyOutput("g_perfil_edad", height = "340px"))
          ),
          fluidRow(
            caja(ancho = 6, plotlyOutput("g_perfil_pesos", height = "340px")),
            caja(ancho = 6, plotlyOutput("g_perfil_var", height = "340px"))
          )
        ),

        # ── CONTRATOS Y FLUJOS ───────────────────────────────────────
        tabItem("flujos",
          fluidRow(caja(plotlyOutput("g_contratos", height = "360px"))),
          fluidRow(
            column(12, checkboxGroupInput("flu_reg", "Regímenes (altas y bajas):",
                                          choices = setNames(names(regimenes_flujos), regimenes_flujos),
                                          selected = names(regimenes_flujos), inline = TRUE))
          ),
          fluidRow(
            caja(ancho = 6, plotlyOutput("g_altas_bajas", height = "340px")),
            caja(ancho = 6, plotlyOutput("g_saldo", height = "340px"))
          ),
          fluidRow(caja(plotlyOutput("g_prestaciones", height = "360px"))),
          fluidRow(column(12, p(class = "nota",
            "El fichero de altas y bajas del año en curso cambia de nombre cada mes en la web de la TGSS; ",
            "si esta serie se queda atrás, actualiza el enlace en config_fuentes.R.")))
        ),

        # ── COMPARATIVA ──────────────────────────────────────────────
        tabItem("comparativa",
          fluidRow(
            column(5, selectizeInput("cmp_terr", "Territorios:", choices = opciones_territorio(),
                                     multiple = TRUE, options = list(maxItems = 8))),
            column(3, selectInput("cmp_ind", "Indicador:", choices = opciones_indicadores(), selected = "afiliacion")),
            column(4, radioButtons("cmp_met", "Mostrar como:",
                                   c("Índice (primer mes = 100)", "Variación interanual", "Media móvil 12 meses", "Nivel"),
                                   inline = TRUE))
          ),
          fluidRow(caja(plotlyOutput("g_comparativa", height = "450px"))),
          fluidRow(caja(DTOutput("t_comparativa")))
        ),

        # ── DATOS ────────────────────────────────────────────────────
        tabItem("datos",
          fluidRow(
            column(4, selectizeInput("dat_terr", "Territorios:", choices = opciones_territorio(),
                                     multiple = TRUE)),
            column(5, selectizeInput("dat_ind", "Indicadores:", choices = opciones_indicadores(), multiple = TRUE,
                                     selected = c("afiliacion", "paro", "tasa_paro_aprox", "contratos", "temporalidad"))),
            column(3, br(), downloadButton("dat_xlsx", "Descargar Excel"), downloadButton("dat_csv", "CSV"))
          ),
          fluidRow(caja(DTOutput("t_datos"))),
          fluidRow(caja(titulo = "Notas metodológicas", uiOutput("notas")))
        )
      )
    )
  )
)

# ══════════════════════════════════════════════════════════════════════
#  SERVER
# ══════════════════════════════════════════════════════════════════════

server <- function(input, output, session) {

  # ── Recarga de datos cuando el proceso en segundo plano termina ──
  version_datos <- reactivePoll(
    5000, session,
    checkFunc = function() if (file.exists(ruta_panel)) file.mtime(ruta_panel) else NA,
    valueFunc = function() { cargar_datos(); Sys.time() }
  )

  estado <- reactive({ invalidateLater(3000); estado_bg() })

  observeEvent(version_datos(), {
    nuevas <- periodos_disponibles()
    actual <- isolate(input$periodo)
    # Si estaba viendo el último mes, salta al nuevo último mes
    sel <- if (is.null(actual) || !actual %in% nuevas || actual == opciones_periodo[1]) nuevas[1] else actual
    if (!identical(nuevas, opciones_periodo)) {
      opciones_periodo <<- nuevas
      updateSelectInput(session, "periodo", choices = nuevas, selected = sel)
      showNotification(paste("Datos actualizados hasta", names(nuevas)[1]), type = "message", duration = 8)
    }
  }, ignoreInit = TRUE)

  output$aviso_actualizacion <- renderUI({
    if (estado() != "en_curso") return(NULL)
    tags$div(class = "alert alert-info", style = "margin-bottom:10px;",
             icon("rotate"), " Comprobando si hay datos nuevos de TGSS y SEPE. ",
             "Si los hay, la página se actualizará sola en uno o dos minutos.")
  })

  output$fecha_datos <- renderUI({
    version_datos()
    tagList("Datos actualizados: ", format(datos$actualizado, "%d/%m/%Y %H:%M"))
  })

  per    <- reactive({ version_datos(); as.Date(req(input$periodo)) })
  desde  <- reactive(per() %m-% months(as.integer(input$ventana) - 1))
  terr   <- reactive(req(input$territorio))
  comp   <- reactive(req(input$comparacion))
  ids_tc <- reactive(unique(c(terr(), comp())))

  # Al cambiar de territorio, se propone comparar con el territorio superior
  observeEvent(input$territorio, {
    padre <- territorios$padre[territorios$id == input$territorio]
    updateSelectizeInput(session, "comparacion", selected = if (is.na(padre)) "ES" else padre)
    updateSelectizeInput(session, "cmp_terr", selected = unique(c(input$territorio, padre[!is.na(padre)], "ES")))
    updateSelectizeInput(session, "dat_terr", selected = input$territorio)
  })

  if (hay_captura) {
    observeEvent(input$btn_captura, {
      shinyscreenshot::screenshot(id = "cuerpo_app", scale = 2,
                                  filename = paste0("captura_", input$tabs, "_", Sys.Date()))
    })
  }

  output$titulo <- renderUI({
    tags$div(class = "titulo-app",
             paste0("Mercado de trabajo · ", nombre_terr(terr()), " · ", toupper(mes_largo(per()))),
             if (hay_logo) tags$img(src = "logo_ccoo.jpg", height = "48px",
                                    style = "position:absolute; right:0; top:0;"))
  })

  # ── KPI ───────────────────────────────────────────────────────────
  kpi <- function(ind, icono, etiqueta = NULL, extra = NULL) {
    cat <- info_ind(ind)
    r   <- dato(terr(), ind, per())
    etiqueta <- etiqueta %||% cat$etiqueta
    if (is.null(r)) {
      return(valueBox("s/d", HTML(paste0("<b>", etiqueta, "</b><br>Sin dato para ", mes_largo(per()))),
                      icon = icon(icono), color = "light-blue"))
    }
    ratio <- cat$tipo == "ratio"
    suf   <- if (ratio) " pp" else ""
    linea_var <- function(abs, pct) {
      if (ratio || cat$tipo == "saldo") fmt_signo(abs, if (ratio) 2 else 0, suf)
      else paste0(fmt_signo(abs, 0), " · ", fmt_signo(pct, 2, " %"))
    }
    valor <- paste0(fmt_num(r$valor, cat$dec), if (grepl("%", cat$etiqueta)) " %" else "")
    sub <- paste0("<b>", etiqueta, "</b><br>",
                  "Mes: ", linea_var(r$var_m_abs, r$var_m_pct), "<br>",
                  "Año: ", linea_var(r$var_a_abs, r$var_a_pct),
                  if (!is.null(extra)) paste0("<br>", extra))
    ref <- if (cat$tipo == "saldo") r$valor else r$var_a_abs
    color <- if (cat$sentido == 0 || is.na(ref)) "light-blue" else if (ref * cat$sentido >= 0) "green" else "red"
    valueBox(valor, HTML(sub), icon = icon(icono), color = color)
  }

  output$kpi_afil      <- renderValueBox(kpi("afiliacion", "users", "Afiliación media"))
  output$kpi_paro      <- renderValueBox(kpi("paro", "user-minus", "Paro registrado"))
  output$kpi_tasa      <- renderValueBox(kpi("tasa_paro_aprox", "percent"))
  output$kpi_contratos <- renderValueBox({
    t <- dato(terr(), "temporalidad", per())
    kpi("contratos", "file-signature",
        extra = if (!is.null(t)) paste0("Temporales: ", fmt_num(t$valor, 1), " %"))
  })
  output$kpi_ext   <- renderValueBox({
    p <- dato(terr(), "peso_extranjeros_afil", per())
    kpi("afil_extranjera", "globe", extra = if (!is.null(p)) paste0("Peso: ", fmt_num(p$valor, 1), " % de la afiliación"))
  })
  output$kpi_saldo <- renderValueBox(kpi("saldo_altas_bajas", "right-left"))
  output$kpi_prest <- renderValueBox({
    b <- dato(terr(), "beneficiarias_sobre_paro", per())
    kpi("prestaciones", "hand-holding-heart",
        extra = if (!is.null(b)) paste0(fmt_num(b$valor, 1), " % sobre el paro registrado"))
  })

  # ── LECTURA AUTOMÁTICA ───────────────────────────────────────────
  output$lectura <- renderUI({
    t <- terr(); cmp <- comp(); m <- per()
    verbo <- function(x, sube, baja) if (is.na(x)) NULL else if (x >= 0) sube else baja
    frases <- list()

    a <- dato(t, "afiliacion", m)
    if (!is.null(a)) {
      frases$afil <- paste0(
        "En ", mes_largo(m), ", la afiliación media a la Seguridad Social ", en_terr(t), " se sitúa en ",
        fmt_num(a$valor), " personas. ",
        if (!is.na(a$var_m_abs)) paste0("Respecto al mes anterior ", verbo(a$var_m_abs, "aumenta", "disminuye"),
                                         " en ", fmt_num(abs(a$var_m_abs)), " personas, un ",
                                         fmt_num(abs(a$var_m_pct), 2), " %. "),
        if (!is.na(a$var_a_abs)) paste0("En el último año ", verbo(a$var_a_abs, "crece", "cae"),
                                         " en ", fmt_num(abs(a$var_a_abs)), " personas, un ",
                                         fmt_num(abs(a$var_a_pct), 2), " %."))
    }
    pa <- dato(t, "paro", m)
    if (!is.null(pa)) {
      pm <- dato(t, "peso_mujeres_paro", m)
      frases$paro <- paste0(
        "El paro registrado alcanza a ", fmt_num(pa$valor), " personas. ",
        if (!is.na(pa$var_m_abs)) paste0("En el mes ", verbo(pa$var_m_abs, "sube", "baja"), " en ",
                                          fmt_num(abs(pa$var_m_abs)), " personas, un ",
                                          fmt_num(abs(pa$var_m_pct), 2), " %. "),
        if (!is.na(pa$var_a_abs)) paste0("En el último año ", verbo(pa$var_a_abs, "sube", "baja"), " en ",
                                          fmt_num(abs(pa$var_a_abs)), " personas, un ",
                                          fmt_num(abs(pa$var_a_pct), 2), " %. "),
        if (!is.null(pm)) paste0("Las mujeres son el ", fmt_num(pm$valor, 1), " % de la población en paro."))
    }
    tp <- dato(t, "tasa_paro_aprox", m)
    if (!is.null(tp) && !is.na(tp$var_a_abs)) {
      frases$tasa <- paste0(
        "La tasa de paro registrado aproximada, que relaciona el paro con la suma de paro y afiliación, es del ",
        fmt_num(tp$valor, 2), " %, ", fmt_num(abs(tp$var_a_abs), 2), " puntos ",
        verbo(tp$var_a_abs, "más", "menos"), " que hace un año.")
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
        frases$comp <- paste0(
          "Como referencia, ", en_terr(cmp), " la afiliación varía un ", fmt_signo(ac$var_a_pct, 2, " %"),
          " interanual y el paro un ", fmt_signo(pc$var_a_pct, 2, " %"), ". ",
          {
            ev_a <- if (a$var_a_pct >= ac$var_a_pct) "mejor" else "peor"
            ev_p <- if (pa$var_a_pct <= pc$var_a_pct) "mejor" else "peor"
            if (ev_a == ev_p) {
              paste0("Por tanto, ", en_terr(t), " tanto la afiliación como el paro evolucionan ", ev_a,
                     " que ", en_terr(cmp), ".")
            } else {
              paste0("Por tanto, ", en_terr(t), " la afiliación evoluciona ", ev_a, " que ", en_terr(cmp),
                     ", mientras que el paro evoluciona ", ev_p, ".")
            }
          })
      }
    }
    if (!length(frases)) return(tags$p("Sin datos para este mes y territorio."))
    tagList(lapply(frases, tags$p))
  })

  # ── RESUMEN: gráficos ────────────────────────────────────────────
  output$g_resumen_niveles <- renderPlotly({
    d <- serie(terr(), c("afiliacion", "paro"), desde(), per())
    if (!nrow(d)) return(grafico_vacio())
    da <- d |> filter(indicador == "afiliacion") |> transmute(periodo, y = valor)
    dp <- d |> filter(indicador == "paro") |> transmute(periodo, y = valor)
    plot_ly() |>
      linea(da, "Afiliación media", col_afil) |>
      linea(dp, "Paro registrado", col_paro, eje = "y2") |>
      maquetar(paste("Afiliación media y paro registrado ·", nombre_terr(terr())), fechas = d$periodo) |>
      layout(yaxis = list(title = list(text = "Afiliación", font = list(color = col_afil))),
             yaxis2 = list(title = list(text = "Paro", font = list(color = col_paro)), overlaying = "y",
                           side = "right", tickformat = ",.0f", showgrid = FALSE),
             margin = list(r = 70))
  })

  barras_var_comp <- function(ind, titulo) {
    d <- serie(ids_tc(), ind, desde(), per()) |> filter(!is.na(var_a_pct))
    if (!nrow(d)) return(grafico_vacio())
    sentido <- info_ind(ind)$sentido
    p <- plot_ly()
    dt <- d |> filter(id == terr()) |> transmute(periodo, y = var_a_pct)
    p <- p |> add_trace(data = dt, x = ~periodo, y = ~y, type = "bar", name = nombre_terr(terr()),
                        marker = list(color = color_variacion(dt$y, sentido)),
                        hovertemplate = paste0(nombre_terr(terr()), ": %{y:,.2f} %<extra></extra>"))
    if (comp() != terr()) {
      dc <- d |> filter(id == comp()) |> transmute(periodo, y = var_a_pct)
      p <- p |> linea(dc, nombre_terr(comp()), col_comp, dec = 2, dash = "dot", sufijo = " %")
    }
    maquetar(p, titulo, eje_y = "%", fechas = d$periodo, formato_y = ",.1f")
  }
  output$g_resumen_var_afil <- renderPlotly(barras_var_comp("afiliacion", "Afiliación · variación interanual (%)"))
  output$g_resumen_var_paro <- renderPlotly(barras_var_comp("paro", "Paro registrado · variación interanual (%)"))

  # ── EVOLUCIÓN ────────────────────────────────────────────────────
  output$evo_ui <- renderUI({
    n <- length(input$evo_ind)
    alto <- if (input$evo_tr %in% c("Nivel", "Media móvil 12 meses")) max(1, n) * 260 else 480
    plotlyOutput("g_evolucion", height = paste0(alto, "px"))
  })

  output$g_evolucion <- renderPlotly({
    inds <- req(input$evo_ind)
    ids  <- if (isTRUE(input$evo_comp)) ids_tc() else terr()
    d    <- serie(ids, inds, desde(), per())
    if (!nrow(d)) return(grafico_vacio())
    tr <- input$evo_tr

    estilo <- function(id) if (id == terr()) "solid" else "dot"

    if (tr %in% c("Nivel", "Media móvil 12 meses")) {
      graficos <- lapply(inds, function(ind) {
        cat <- info_ind(ind)
        dd <- d |> filter(indicador == ind) |> mutate(y = if (tr == "Nivel") valor else mm12)
        if (!es_ratio(ind)) dd <- dd |> filter(id == terr())
        p <- plot_ly()
        for (i in unique(dd$id)) {
          p <- p |> linea(dd |> filter(id == i, !is.na(y)), paste0(etiqueta_ind(ind), " · ", nombre_terr(i)),
                          paleta[match(ind, inds)], dec = cat$dec, dash = estilo(i))
        }
        p |> layout(yaxis = list(tickformat = if (cat$dec == 0) ",.0f" else ",.1f"),
                    annotations = list(list(text = etiqueta_ind(ind), x = 0, xref = "paper", xanchor = "left",
                                            y = 1.08, yref = "paper", showarrow = FALSE, font = list(size = 13))))
      })
      subplot(graficos, nrows = length(graficos), shareX = TRUE, titleY = FALSE, margin = 0.06) |>
        maquetar(fechas = d$periodo, formato_y = NULL) |>
        layout(showlegend = FALSE, margin = list(t = 40))
    } else {
      d <- d |>
        group_by(id, indicador) |>
        arrange(periodo, .by_group = TRUE) |>
        mutate(y = case_when(
          tr == "Índice (primer mes = 100)" ~ 100 * valor / first(valor),
          tr == "Variación interanual" & es_ratio(indicador) ~ var_a_abs,
          tr == "Variación interanual" ~ var_a_pct,
          tr == "Variación mensual" & es_ratio(indicador) ~ var_m_abs,
          TRUE ~ var_m_pct)) |>
        ungroup() |>
        filter(!is.na(y))
      p <- plot_ly()
      for (ind in inds) for (i in ids) {
        dd <- d |> filter(indicador == ind, id == i)
        if (!nrow(dd)) next
        unidad <- if (grepl("Variación", tr) && es_ratio(ind)) " (pp)" else ""
        p <- p |> linea(dd, paste0(etiqueta_ind(ind), unidad, " · ", nombre_terr(i)),
                        paleta[match(ind, inds)], dec = 2, dash = estilo(i))
      }
      eje <- switch(tr, "Índice (primer mes = 100)" = "Índice", "%")
      maquetar(p, fechas = d$periodo, eje_y = eje, formato_y = ",.1f")
    }
  })

  # ── TERRITORIOS ──────────────────────────────────────────────────
  ids_nivel <- reactive({
    if (input$ter_nivel == "Comunidades autónomas") {
      territorios$id[territorios$nivel == "Comunidad autónoma"]
    } else {
      pr <- territorios |> filter(nivel == "Provincia")
      ccaa_sel <- switch(substr(terr(), 1, 2),
                         CA = terr(),
                         PR = territorios$padre[territorios$id == terr()],
                         NA)
      if (isTRUE(input$ter_solo_ccaa) && !is.na(ccaa_sel)) pr <- pr |> filter(padre == ccaa_sel)
      pr$id
    }
  })

  output$g_ranking <- renderPlotly({
    ind <- input$ter_ind; met <- input$ter_met
    ratio <- es_ratio(ind)
    col_y <- switch(met,
                    "Variación interanual (%)" = if (ratio) "var_a_abs" else "var_a_pct",
                    "Variación mensual (%)" = if (ratio) "var_m_abs" else "var_m_pct",
                    "Variación interanual (absoluta)" = "var_a_abs",
                    "Nivel" = "valor")
    unidad <- if (col_y %in% c("var_a_pct", "var_m_pct")) " %" else if (ratio && col_y != "valor") " pp" else ""
    d <- panel |>
      filter(id %in% c(ids_nivel(), "ES"), indicador == ind, periodo == per()) |>
      mutate(y = .data[[col_y]], nombre = nombre_terr(id)) |>
      filter(!is.na(y)) |>
      arrange(y)
    if (!nrow(d)) return(grafico_vacio())
    sentido <- info_ind(ind)$sentido
    colores <- if (col_y == "valor") rep(col_afil, nrow(d)) else color_variacion(d$y, sentido)
    colores[d$id == terr()] <- "#212121"
    colores[d$id == "ES"] <- "#9E9E9E"
    dec <- if (col_y == "valor") info_ind(ind)$dec else 2
    plot_ly(d, x = ~y, y = ~factor(nombre, levels = nombre), type = "bar", orientation = "h",
            marker = list(color = colores),
            text = paste0(fmt_num(d$y, dec), unidad), textposition = "outside", cliponaxis = FALSE,
            hovertemplate = paste0("%{y}: %{x:,.", dec, "f}", unidad, "<extra></extra>")) |>
      maquetar(paste0(etiqueta_ind(ind), " · ", met, " · ", etiqueta_mes(per()))) |>
      layout(yaxis = list(title = "", tickformat = NULL), xaxis = list(title = "", tickformat = if (col_y == "valor") ",.0f" else ",.2~f"),
             hovermode = "closest", margin = list(l = 160, r = 60))
  })

  output$g_dispersion <- renderPlotly({
    d <- panel |>
      filter(id %in% c(ids_nivel(), "ES"), indicador %in% c("afiliacion", "paro"), periodo == per()) |>
      select(id, indicador, var_a_pct) |>
      pivot_wider(names_from = indicador, values_from = var_a_pct) |>
      filter(!is.na(afiliacion), !is.na(paro)) |>
      mutate(nombre = nombre_terr(id))
    if (!nrow(d)) return(grafico_vacio("Faltan datos de afiliación o paro para este mes"))
    es <- d |> filter(id == "ES"); d <- d |> filter(id != "ES")
    col <- ifelse(d$id == terr(), col_paro, col_afil)
    p <- plot_ly(d, x = ~afiliacion, y = ~paro, type = "scatter", mode = "markers+text",
                 text = ~nombre, textposition = "top center",
                 marker = list(size = ifelse(d$id == terr(), 14, 10), color = col, opacity = 0.85),
                 hovertemplate = "<b>%{text}</b><br>Afiliación: %{x:,.2f} %<br>Paro: %{y:,.2f} %<extra></extra>")
    lineas <- list()
    if (nrow(es)) {
      lineas <- list(
        list(type = "line", x0 = es$afiliacion, x1 = es$afiliacion, y0 = 0, y1 = 1, yref = "paper",
             line = list(dash = "dash", color = "#9E9E9E")),
        list(type = "line", y0 = es$paro, y1 = es$paro, x0 = 0, x1 = 1, xref = "paper",
             line = list(dash = "dash", color = "#9E9E9E")))
    }
    p |>
      maquetar(paste0("Variación interanual de afiliación y paro · ", etiqueta_mes(per()))) |>
      layout(xaxis = list(title = "Afiliación · var. interanual (%)", tickformat = ",.2~f"),
             yaxis = list(title = "Paro registrado · var. interanual (%)", tickformat = ",.2~f"),
             shapes = lineas, hovermode = "closest", showlegend = FALSE)
  })

  # ── SECTORES ─────────────────────────────────────────────────────
  sectores <- tibble::tibble(
    sector = c("Agricultura", "Industria", "Construcción", "Servicios", "Sin empleo anterior"),
    afil   = c("afil_rg_agricultura", "afil_rg_industria", "afil_rg_construccion", "afil_rg_servicios", NA),
    paro   = c("paro_agricultura", "paro_industria", "paro_construccion", "paro_servicios", "paro_sin_empleo")
  )

  output$g_sect_var <- renderPlotly({
    d <- panel |> filter(id == terr(), periodo == per())
    v <- function(inds) d$var_a_pct[match(inds, d$indicador)]
    s <- sectores |> mutate(v_afil = v(afil), v_paro = v(paro))
    if (all(is.na(c(s$v_afil, s$v_paro)))) return(grafico_vacio())
    plot_ly(s, x = ~sector) |>
      add_bars(y = ~v_afil, name = "Afiliación (R. General)", marker = list(color = col_afil),
               hovertemplate = "Afiliación: %{y:,.2f} %<extra></extra>") |>
      add_bars(y = ~v_paro, name = "Paro registrado", marker = list(color = col_paro),
               hovertemplate = "Paro: %{y:,.2f} %<extra></extra>") |>
      maquetar(paste0("Variación interanual por sector · ", nombre_terr(terr()), " · ", etiqueta_mes(per())),
               eje_y = "%", formato_y = ",.1f") |>
      layout(xaxis = list(title = "", categoryorder = "array", categoryarray = sectores$sector), barmode = "group")
  })

  lineas_sector <- function(col_ind, titulo, indice = FALSE) {
    s <- sectores |> filter(!is.na(.data[[col_ind]]))
    d <- serie(terr(), s[[col_ind]], desde(), per())
    if (!nrow(d)) return(grafico_vacio())
    p <- plot_ly()
    for (k in seq_len(nrow(s))) {
      dd <- d |> filter(indicador == s[[col_ind]][k]) |> arrange(periodo) |>
        mutate(y = if (indice) 100 * valor / first(valor) else valor)
      p <- p |> linea(dd, s$sector[k], col_sector[[s$sector[k]]], dec = if (indice) 1 else 0)
    }
    maquetar(p, titulo, fechas = d$periodo, eje_y = if (indice) "Índice" else "Personas",
             formato_y = if (indice) ",.1f" else ",.0f")
  }
  output$g_sect_paro <- renderPlotly(lineas_sector("paro", "Paro registrado por sector"))
  output$g_sect_afil <- renderPlotly(lineas_sector("afil", "Afiliación R. General por sector (primer mes = 100)", indice = TRUE))

  # ── PERFIL DEL PARO ──────────────────────────────────────────────
  lineas_grupos <- function(inds, nombres, colores, titulo) {
    d <- serie(terr(), inds, desde(), per())
    if (!nrow(d)) return(grafico_vacio())
    p <- plot_ly()
    for (k in seq_along(inds)) {
      p <- p |> linea(d |> filter(indicador == inds[k]) |> transmute(periodo, y = valor), nombres[k], colores[k])
    }
    maquetar(p, titulo, fechas = d$periodo, eje_y = "Personas")
  }
  output$g_perfil_sexo <- renderPlotly(lineas_grupos(c("paro_mujeres", "paro_hombres"), c("Mujeres", "Hombres"),
                                                     c("#8E44AD", "#16A085"), "Paro registrado por sexo"))
  output$g_perfil_edad <- renderPlotly(lineas_grupos(c("paro_menores25", "paro_25ymas"),
                                                     c("Menores de 25 años", "25 años y más"),
                                                     c("#F39C12", "#1F5A96"), "Paro registrado por edad"))

  output$g_perfil_pesos <- renderPlotly({
    d <- serie(ids_tc(), c("peso_mujeres_paro", "peso_menores25_paro"), desde(), per())
    if (!nrow(d)) return(grafico_vacio())
    p <- plot_ly()
    for (ind in c("peso_mujeres_paro", "peso_menores25_paro")) for (i in ids_tc()) {
      p <- p |> linea(d |> filter(indicador == ind, id == i) |> transmute(periodo, y = valor),
                      paste0(if (ind == "peso_mujeres_paro") "Mujeres" else "Menores de 25", " · ", nombre_terr(i)),
                      if (ind == "peso_mujeres_paro") "#8E44AD" else "#F39C12", dec = 2,
                      dash = if (i == terr()) "solid" else "dot", sufijo = " %")
    }
    maquetar(p, "Peso en el paro registrado (%)", fechas = d$periodo, eje_y = "%", formato_y = ",.1f")
  })

  output$g_perfil_var <- renderPlotly({
    grupos <- c(paro_mujeres = "Mujeres", paro_hombres = "Hombres",
                paro_menores25 = "Menores de 25", paro_25ymas = "25 y más")
    d <- panel |> filter(id %in% ids_tc(), indicador %in% names(grupos), periodo == per()) |>
      mutate(grupo = factor(grupos[indicador], levels = grupos))
    if (!nrow(d)) return(grafico_vacio())
    p <- plot_ly()
    for (i in ids_tc()) {
      dd <- d |> filter(id == i)
      p <- p |> add_bars(data = dd, x = ~grupo, y = ~var_a_pct, name = nombre_terr(i),
                         marker = list(color = if (i == terr()) col_paro else col_comp),
                         hovertemplate = paste0(nombre_terr(i), ": %{y:,.2f} %<extra></extra>"))
    }
    maquetar(p, paste0("Paro · variación interanual por grupo · ", etiqueta_mes(per())),
             eje_y = "%", formato_y = ",.1f") |>
      layout(barmode = "group", hovermode = "x unified")
  })

  # ── CONTRATOS Y FLUJOS ───────────────────────────────────────────
  output$g_contratos <- renderPlotly({
    d <- serie(terr(), c("contratos_indefinidos", "contratos_temporales", "temporalidad"), desde(), per())
    if (!nrow(d)) return(grafico_vacio())
    g <- function(i) d |> filter(indicador == i) |> transmute(periodo, y = valor)
    plot_ly() |>
      barras(g("contratos_indefinidos"), "Indefinidos", "#2CA25F") |>
      barras(g("contratos_temporales"), "Temporales", "#FD8D3C") |>
      linea(g("temporalidad"), "Temporalidad (%)", "#424242", dec = 1, eje = "y2", sufijo = " %") |>
      maquetar(paste("Contratos registrados ·", nombre_terr(terr())), fechas = d$periodo, eje_y = "Contratos") |>
      layout(barmode = "stack",
             yaxis2 = list(title = "% temporales", overlaying = "y", side = "right", showgrid = FALSE,
                           tickformat = ",.0f", rangemode = "tozero"),
             margin = list(r = 70))
  })

  flujos <- reactive({
    regs <- req(input$flu_reg)
    d <- serie(terr(), c(paste0("altas_", regs), paste0("bajas_", regs)), desde(), per())
    if (!nrow(d)) return(tibble::tibble(periodo = as.Date(character()), altas = numeric(), bajas = numeric(), saldo = numeric()))
    d |>
      mutate(tipo = sub("_.*", "", indicador)) |>
      group_by(periodo, tipo) |>
      summarise(valor = sum(valor), .groups = "drop") |>
      pivot_wider(names_from = tipo, values_from = valor) |>
      mutate(saldo = altas - bajas)
  })

  output$g_altas_bajas <- renderPlotly({
    d <- flujos()
    if (!nrow(d)) return(grafico_vacio("Sin datos de altas y bajas para esta selección"))
    plot_ly() |>
      linea(transmute(d, periodo, y = altas), "Altas", col_bueno) |>
      linea(transmute(d, periodo, y = bajas), "Bajas", col_malo) |>
      maquetar("Altas y bajas en afiliación", fechas = d$periodo, eje_y = "Personas")
  })

  output$g_saldo <- renderPlotly({
    d <- flujos()
    if (!nrow(d)) return(grafico_vacio("Sin datos de altas y bajas para esta selección"))
    plot_ly(d, x = ~periodo, y = ~saldo, type = "bar",
            marker = list(color = color_variacion(d$saldo, 1)),
            hovertemplate = "Saldo: %{y:,.0f}<extra></extra>") |>
      maquetar("Saldo altas − bajas", fechas = d$periodo, eje_y = "Personas")
  })

  output$g_prestaciones <- renderPlotly({
    tipos <- c(prest_contributiva = "Contributiva", prest_subsidio = "Subsidio",
               prest_rai = "RAI", prest_agraria = "Subsidio agrario")
    d <- serie(terr(), c(names(tipos), "beneficiarias_sobre_paro"), desde(), per())
    if (!nrow(d)) return(grafico_vacio())
    p <- plot_ly()
    cols <- c("#1F5A96", "#6BAED6", "#F39C12", "#90C057")
    for (k in seq_along(tipos)) {
      p <- p |> barras(d |> filter(indicador == names(tipos)[k]) |> transmute(periodo, y = valor), tipos[k], cols[k])
    }
    p |>
      linea(d |> filter(indicador == "beneficiarias_sobre_paro") |> transmute(periodo, y = valor),
            "Beneficiarias sobre paro (%)", "#424242", dec = 1, eje = "y2", sufijo = " %") |>
      maquetar(paste("Personas beneficiarias de prestaciones ·", nombre_terr(terr())),
               fechas = d$periodo, eje_y = "Personas") |>
      layout(barmode = "stack",
             yaxis2 = list(title = "%", overlaying = "y", side = "right", showgrid = FALSE,
                           tickformat = ",.0f", rangemode = "tozero"),
             margin = list(r = 70))
  })

  # ── COMPARATIVA ──────────────────────────────────────────────────
  datos_cmp <- reactive({
    ids <- req(input$cmp_terr); ind <- input$cmp_ind; met <- input$cmp_met
    serie(ids, ind, desde(), per()) |>
      group_by(id) |> arrange(periodo, .by_group = TRUE) |>
      mutate(y = switch(met,
                        "Índice (primer mes = 100)" = 100 * valor / first(valor),
                        "Variación interanual" = if (es_ratio(ind)) var_a_abs else var_a_pct,
                        "Media móvil 12 meses" = mm12,
                        valor)) |>
      ungroup() |> filter(!is.na(y))
  })

  output$g_comparativa <- renderPlotly({
    d <- datos_cmp()
    if (!nrow(d)) return(grafico_vacio())
    ind <- input$cmp_ind
    dec <- if (input$cmp_met %in% c("Nivel", "Media móvil 12 meses")) info_ind(ind)$dec else 2
    p <- plot_ly()
    ids <- input$cmp_terr
    for (k in seq_along(ids)) {
      p <- p |> linea(d |> filter(id == ids[k]), nombre_terr(ids[k]), paleta[k], dec = dec)
    }
    maquetar(p, paste0(etiqueta_ind(ind), " · ", input$cmp_met), fechas = d$periodo,
             formato_y = if (dec == 0) ",.0f" else ",.1f")
  })

  output$t_comparativa <- renderDT({
    ind <- input$cmp_ind; dec <- info_ind(ind)$dec; ratio <- es_ratio(ind)
    d <- panel |> filter(id %in% req(input$cmp_terr), indicador == ind, periodo == per())
    if (!nrow(d)) return(datatable(data.frame(Mensaje = "Sin datos")))
    tabla <- d |>
      transmute(Territorio = nombre_terr(id),
                Valor = fmt_num(valor, dec),
                `Var. mensual` = fmt_signo(var_m_abs, if (ratio) 2 else 0, if (ratio) " pp" else ""),
                `Var. mensual (%)` = fmt_signo(var_m_pct, 2, " %"),
                `Var. interanual` = fmt_signo(var_a_abs, if (ratio) 2 else 0, if (ratio) " pp" else ""),
                `Var. interanual (%)` = fmt_signo(var_a_pct, 2, " %"))
    datatable(tabla, rownames = FALSE, options = list(dom = "t", ordering = FALSE),
              caption = paste(etiqueta_ind(ind), "·", mes_largo(per())))
  })

  # ── DATOS ────────────────────────────────────────────────────────
  datos_tabla <- reactive({
    ids <- req(input$dat_terr); inds <- req(input$dat_ind)
    panel |>
      filter(id %in% ids, indicador %in% inds, periodo >= desde(), periodo <= per()) |>
      transmute(Territorio = nombre_terr(id), Periodo = format(periodo, "%Y-%m"),
                Indicador = etiqueta_ind(indicador), Valor = valor,
                `Var. mensual` = var_m_abs, `Var. mensual (%)` = var_m_pct,
                `Var. interanual` = var_a_abs, `Var. interanual (%)` = var_a_pct) |>
      arrange(Territorio, Indicador, desc(Periodo))
  })

  output$t_datos <- renderDT({
    datatable(datos_tabla(), rownames = FALSE, filter = "top",
              options = list(pageLength = 25, scrollX = TRUE,
                             language = list(url = "//cdn.datatables.net/plug-ins/1.13.6/i18n/es-ES.json"))) |>
      formatRound(c("Valor", "Var. mensual", "Var. interanual"), digits = 2, mark = ".", dec.mark = ",") |>
      formatRound(c("Var. mensual (%)", "Var. interanual (%)"), digits = 2, mark = ".", dec.mark = ",")
  })

  output$dat_xlsx <- downloadHandler(
    filename = function() paste0("empleo_paro_", format(per(), "%Y%m"), ".xlsx"),
    content = function(file) writexl::write_xlsx(datos_tabla(), file)
  )
  output$dat_csv <- downloadHandler(
    filename = function() paste0("empleo_paro_", format(per(), "%Y%m"), ".csv"),
    content = function(file) utils::write.csv2(datos_tabla(), file, row.names = FALSE, fileEncoding = "UTF-8")
  )

  output$notas <- renderUI({
    version_datos()
    disp <- datos$disponibilidad |>
      filter(indicador %in% c("afiliacion", "afil_extranjera", "afil_rg_servicios", "paro", "contratos",
                              "altas", "prestaciones")) |>
      mutate(txt = paste0(etiqueta_ind(indicador), ": de ", mes_largo(desde), " a ", mes_largo(hasta)))
    tagList(
      tags$ul(
        tags$li(tags$b("Tasa de paro registrado aproximada: "),
                "paro registrado / (paro registrado + afiliación media) × 100. Es una aproximación: ",
                "la afiliación cuenta puestos de trabajo según la cuenta de cotización y el paro se cuenta por residencia. ",
                "No es la tasa de paro de la EPA."),
        tags$li(tags$b("Personas beneficiarias sobre paro: "),
                "personas beneficiarias de prestaciones / paro registrado. No es la tasa de cobertura oficial del SEPE, ",
                "que usa otro denominador."),
        tags$li(tags$b("Afiliación por sector: "),
                "solo Régimen General. Las secciones CNAE se agrupan en cuatro grandes sectores, ",
                "lo que permite unir la serie CNAE-2009 (hasta 2025) con la CNAE-2025 (desde 2026)."),
        tags$li(tags$b("Agregación: "),
                "todo se calcula por provincia (código INE) y se suma a comunidad autónoma y España. ",
                "Si falta alguna provincia en un mes, el total de ese territorio queda vacío para no publicar cifras incompletas."),
        tags$li(tags$b("Variaciones: "),
                "en tasas y porcentajes, las variaciones se expresan en puntos (pp).")
      ),
      tags$p(tags$b("Disponibilidad de las series (España):")),
      tags$ul(lapply(disp$txt, tags$li))
    )
  })
}

shinyApp(ui, server)
