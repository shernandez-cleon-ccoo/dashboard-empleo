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

for (f in c("R/territorios.R", "R/secciones.R", "R/panel.R", "R/utils_app.R", "R/actualizacion.R")) source(f, encoding = "UTF-8")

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
  secciones <<- datos$secciones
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

# Último dato disponible hasta un mes (para series que se publican más tarde)
dato_ult <- function(id, ind, per) {
  r <- panel[panel$id == id & panel$indicador == ind & panel$periodo <= per, ]
  if (nrow(r)) r[which.max(r$periodo), ] else NULL
}

serie <- function(ids, inds, desde, hasta) {
  panel |>
    filter(id %in% ids, indicador %in% inds, periodo >= desde, periodo <= hasta)
}
geo <- if (file.exists("data/geo.rds")) readRDS("data/geo.rds") else NULL

# Indicadores que tiene sentido ver en mapa (tasas y pesos en valor;
# volúmenes solo en variación, porque provincias grandes y pequeñas no se comparan)
ind_mapa <- c("afiliacion", "afil_extranjera", "peso_extranjeros_afil", "peso_mujeres_afil", "peso_autonomos_afil",
              "paro", "paro_mujeres", "paro_menores25", "paro_extranjeros", "peso_mujeres_paro",
              "peso_menores25_paro", "peso_extranjeros_paro", "contratos",
              "temporalidad", "peso_indefinidos", "prestaciones")

# ══════════════════════════════════════════════════════════════════════
#  UI
# ══════════════════════════════════════════════════════════════════════

caja <- function(..., titulo = NULL, ancho = 12) {
  box(width = ancho, title = titulo, solidHeader = FALSE, status = "danger", ...)
}
nota <- function(...) fluidRow(column(12, p(class = "nota", ...)))
seccion <- function(txt) fluidRow(column(12, h4(class = "seccion", txt)))

ui <- dashboardPage(
  skin = "red",
  do.call(dashboardHeader, c(
    list(title = tags$a(href = "https://www.ccoo.es/castillayleon", target = "_blank", title = "CCOO Castilla y León",
                        tags$img(src = "logo_ccoo.png", alt = "CCOO Castilla y León", class = "logo-ccoo")),
         titleWidth = 260),
    if (hay_captura) list(tags$li(class = "dropdown",
                                  actionButton("btn_captura", "Descargar captura", icon = icon("camera"),
                                               class = "btn-danger", style = "margin:8px 10px 0 0;")))
  )),

  dashboardSidebar(
    width = 260,
    sidebarMenu(
      id = "tabs",
      selectInput("periodo", "Mes de referencia:", choices = opciones_periodo, selected = opciones_periodo[1]),
      selectizeInput("territorio", "Territorio:", choices = opciones_territorio(), selected = "CA07"),
      selectizeInput("comparacion", "Comparar con:", choices = opciones_territorio(), selected = "ES"),
      selectInput("ventana", "Periodo a mostrar:",
                  choices = c("13 meses" = 13, "25 meses" = 25, "5 años" = 61, "10 años" = 121, "Toda la serie" = 999),
                  selected = 25),
      checkboxInput("mismo_mes", "Solo el mismo mes de cada año", FALSE),
      menuItem("Resumen",               tabName = "resumen",      icon = icon("gauge")),
      menuItem("Evolución",             tabName = "evolucion",    icon = icon("chart-line")),
      menuItem("Mapas",                 tabName = "mapas",        icon = icon("map")),
      menuItem("Afiliación total",      tabName = "afiliacion",   icon = icon("id-card")),
      menuItem("Afiliación extranjera", tabName = "extranjera",   icon = icon("earth-europe")),
      menuItem("Perfil del paro",       tabName = "perfil",       icon = icon("users")),
      menuItem("Sectores",              tabName = "sectores",     icon = icon("industry")),
      menuItem("Contratación",          tabName = "contratos",    icon = icon("file-contract")),
      menuItem("Altas y bajas",         tabName = "flujos",       icon = icon("right-left")),
      menuItem("Prestaciones",          tabName = "prestaciones", icon = icon("hand-holding-heart")),
      menuItem("Comparativa",           tabName = "comparativa",  icon = icon("code-compare")),
      menuItem("Datos y notas",         tabName = "datos",        icon = icon("table"))
    ),
    tags$div(style = "padding:15px; font-size:12px; color:#ccc;",
             "Fuentes: TGSS (afiliación, altas y bajas) y SEPE (paro registrado, contratos y prestaciones).",
             tags$br(), tags$br(), uiOutput("fecha_datos", inline = TRUE))
  ),

  dashboardBody(
    tags$head(tags$style(HTML("
      .content-wrapper { background:#fff; }
      /* Cabecera fija con el logo de CCOO, siempre visible */
      .main-header { position: fixed; top: 0; left: 0; right: 0; z-index: 1030; }
      .main-header .logo { background:#fff !important; height: 76px; line-height: 76px; padding: 0;
                           border-right: 1px solid #eee; text-align: center; }
      .main-header .logo:hover { background:#fff !important; }
      .main-header .logo img.logo-ccoo { height: 68px; vertical-align: middle; }
      .main-header .navbar { min-height: 76px; }
      .main-header .navbar .sidebar-toggle { padding: 27px 15px; }
      .main-header .navbar .sidebar-toggle::after { content: 'Empleo y paro'; font-family: 'Source Sans Pro', Arial, sans-serif;
                                                    font-size: 20px; font-weight: 600; margin-left: 14px; }
      .main-header .navbar-custom-menu { margin-top: 13px; }
      .main-sidebar { position: fixed; padding-top: 76px; height: 100vh; overflow-y: auto; }
      .content-wrapper, .right-side { padding-top: 76px; }
      @media (max-width: 767px) {
        .main-sidebar { padding-top: 152px; }
        .content-wrapper { padding-top: 152px; }
      }
      .small-box h3 { font-size: clamp(22px, 1.6vw + 10px, 34px); }
      .small-box p  { font-size: 13px; line-height: 1.35; }
      .lectura p    { font-size: 15.5px; line-height: 1.6; margin-bottom: 10px; }
      .nota         { color:#666; font-size:12.5px; }
      h4.seccion    { margin: 18px 0 4px 2px; font-weight: 700; color:#424242; border-bottom: 2px solid #dd4b39; padding-bottom: 4px; }
      .titulo-app   { font-size: 22px; font-weight: 700; margin: 0 0 12px 0; position: relative; min-height: 48px; }
    "))),
    tags$div(
      id = "cuerpo_app", style = "padding: 10px 15px; background:#fff;",
      uiOutput("aviso_actualizacion"),
      uiOutput("titulo"),
      tabItems(

        # ── RESUMEN ──────────────────────────────────────────────────
        tabItem("resumen",
          uiOutput("aviso_resumen"),
          fluidRow(valueBoxOutput("kpi_afil", 3), valueBoxOutput("kpi_paro", 3),
                   valueBoxOutput("kpi_paro_muj", 3), valueBoxOutput("kpi_contratos", 3)),
          fluidRow(valueBoxOutput("kpi_afil_ext", 3), valueBoxOutput("kpi_paro_ext", 3),
                   valueBoxOutput("kpi_saldo", 3), valueBoxOutput("kpi_prest", 3)),
          fluidRow(caja(titulo = "Lectura del mes", div(class = "lectura", uiOutput("lectura")))),
          fluidRow(caja(ancho = 6, plotlyOutput("g_res_afil", height = "300px")),
                   caja(ancho = 6, plotlyOutput("g_res_paro", height = "300px"))),
          fluidRow(caja(ancho = 6, plotlyOutput("g_res_va_afil", height = "300px")),
                   caja(ancho = 6, plotlyOutput("g_res_va_paro", height = "300px")))
        ),

        # ── EVOLUCIÓN ────────────────────────────────────────────────
        tabItem("evolucion",
          fluidRow(column(5, selectInput("evo_ind", "Indicador:", choices = opciones_indicadores(),
                                         selected = "paro"))),
          fluidRow(caja(plotlyOutput("g_evo_nivel", height = "340px"))),
          fluidRow(caja(ancho = 6, plotlyOutput("g_evo_vm", height = "300px")),
                   caja(ancho = 6, plotlyOutput("g_evo_va", height = "300px"))),
          nota("Barras: territorio elegido. Línea de puntos: territorio de comparación. ",
               "En tasas y porcentajes las variaciones son en puntos.")
        ),

        # ── MAPAS ────────────────────────────────────────────────────
        tabItem("mapas",
          fluidRow(
            column(4, selectInput("map_ind", "Indicador:", choices = opciones_indicadores(ind_mapa),
                                  selected = "paro")),
            column(4, radioButtons("map_med", "Medida:", inline = TRUE,
                                   choices = c("Variación interanual", "Variación mensual", "Valor"))),
            column(4, radioButtons("map_nivel", "Nivel:", inline = TRUE,
                                   choices = c("Comunidades autónomas" = "ccaa", "Provincias" = "prov")))
          ),
          fluidRow(caja(ancho = 7, plotlyOutput("g_mapa", height = "600px")),
                   caja(ancho = 5, uiOutput("ranking_ui"))),
          nota("Verde: evolución favorable; rojo: desfavorable. En los volúmenes (afiliación, paro, contratos…) ",
               "el mapa solo muestra variaciones, porque el tamaño de cada territorio no es comparable. ",
               "El recuadro marca las Islas Canarias, desplazadas.")
        ),

        # ── AFILIACIÓN ───────────────────────────────────────────────
        tabItem("afiliacion",
          seccion("Por sexo"),
          fluidRow(caja(ancho = 6, plotlyOutput("g_afil_sexo", height = "300px")),
                   caja(ancho = 6, plotlyOutput("g_afil_peso_mujeres", height = "300px"))),
          seccion("Por régimen"),
          fluidRow(caja(ancho = 6, plotlyOutput("g_afil_regimen", height = "300px")),
                   caja(ancho = 6, plotlyOutput("g_afil_peso_autonomos", height = "300px"))),
          seccion("Variación interanual por grupo"),
          fluidRow(caja(plotlyOutput("g_afil_var_grupos", height = "320px")))
        ),

        # ── AFILIACIÓN EXTRANJERA ────────────────────────────────────
        tabItem("extranjera",
          uiOutput("aviso_ext"),
          fluidRow(valueBoxOutput("kpi_ext_afil", 3), valueBoxOutput("kpi_ext_peso", 3),
                   valueBoxOutput("kpi_ext_ue", 3), valueBoxOutput("kpi_ext_no_ue", 3)),
          fluidRow(caja(ancho = 6, plotlyOutput("g_ext_serie", height = "320px")),
                   caja(ancho = 6, plotlyOutput("g_ext_va", height = "320px"))),
          fluidRow(caja(ancho = 6, plotlyOutput("g_ext_peso", height = "320px")),
                   caja(ancho = 6, plotlyOutput("g_ext_peso_mujeres", height = "320px"))),
          seccion("Por origen"),
          fluidRow(caja(plotlyOutput("g_ext_origen", height = "300px"))),
          seccion("Ranking territorial"),
          fluidRow(caja(ancho = 6, plotlyOutput("g_ext_rank_var", height = "460px")),
                   caja(ancho = 6, plotlyOutput("g_ext_rank_peso", height = "460px"))),
          seccion("Por sección de actividad"),
          fluidRow(
            column(4, radioButtons("sec_reg", "Régimen:", inline = TRUE,
                                   choices = c("Todos" = "todos", "Régimen General" = "general", "Autónomos/as" = "autonomos"))),
            column(8, radioButtons("sec_vista", "Mostrar:", inline = TRUE,
                                   choices = c("Personas afiliadas", "Peso en la sección (%)",
                                               "Variación interanual (%)", "Gráfico circular")))
          ),
          fluidRow(caja(plotlyOutput("g_ext_secciones", height = "600px"))),
          nota("Ranking: si eliges España se comparan comunidades; si eliges una comunidad o una provincia, ",
               "las provincias de esa comunidad (en mayúsculas, el total del ámbito). ",
               "Secciones: desde 2022. El Régimen General incluye los sistemas especiales agrario (en Agricultura) ",
               "y de hogar (en Hogares). Para comparar años, las secciones de la CNAE-2009 (hasta 2025) y de la ",
               "CNAE-2025 (desde 2026) se agrupan en 21 grupos comunes; «Información y comunicaciones» une la J y la K de la CNAE-2025.")
        ),

        # ── PERFIL DEL PARO ──────────────────────────────────────────
        tabItem("perfil",
          seccion("Por sexo"),
          fluidRow(caja(ancho = 6, plotlyOutput("g_paro_sexo", height = "300px")),
                   caja(ancho = 6, plotlyOutput("g_paro_peso_mujeres", height = "300px"))),
          seccion("Por edad"),
          fluidRow(caja(ancho = 6, plotlyOutput("g_paro_edad", height = "300px")),
                   caja(ancho = 6, plotlyOutput("g_paro_peso_menores", height = "300px"))),
          seccion("Por nacionalidad"),
          fluidRow(caja(ancho = 6, plotlyOutput("g_paro_nac", height = "300px")),
                   caja(ancho = 6, plotlyOutput("g_paro_peso_ext", height = "300px"))),
          fluidRow(caja(plotlyOutput("g_paro_origen", height = "300px"))),
          seccion("Variación interanual por grupo"),
          fluidRow(caja(plotlyOutput("g_paro_var_grupos", height = "320px"))),
          nota("El paro de personas extranjeras por zona de origen (país comunitario o extracomunitario) ",
               "solo se publica por comunidad autónoma: si eliges una provincia se muestra el de su comunidad.")
        ),

        # ── SECTORES ─────────────────────────────────────────────────
        tabItem("sectores",
          fluidRow(caja(ancho = 7, plotlyOutput("g_sect_var", height = "340px")),
                   caja(ancho = 5, plotlyOutput("g_sect_cuota", height = "340px"))),
          seccion("Paro registrado por sector"),
          fluidRow(caja(plotlyOutput("g_sect_paro", height = "440px"))),
          seccion("Afiliación por sector"),
          fluidRow(caja(plotlyOutput("g_sect_afil", height = "440px"))),
          nota("Cada panel tiene su propia escala, para que se vea la evolución de los sectores pequeños. ",
               "La afiliación por sector incluye Régimen General (con los sistemas especiales agrario y de hogar) ",
               "y Autónomos; quedan fuera Mar y Carbón. El paro por sector es el del último empleo.")
        ),

        # ── CONTRATOS ────────────────────────────────────────────────
        tabItem("contratos",
          fluidRow(valueBoxOutput("kpi_contr_total", 4), valueBoxOutput("kpi_contr_indef", 4),
                   valueBoxOutput("kpi_contr_temp", 4)),
          fluidRow(caja(ancho = 6, plotlyOutput("g_contratos", height = "330px")),
                   caja(ancho = 6, plotlyOutput("g_peso_indef", height = "330px"))),
          nota("El mapa de la temporalidad está en la pestaña Mapas.")
        ),

        # ── ALTAS Y BAJAS ────────────────────────────────────────────
        tabItem("flujos",
          fluidRow(column(12, checkboxGroupInput("flu_reg", "Regímenes:",
                                                 choices = setNames(names(regimenes_flujos), regimenes_flujos),
                                                 selected = names(regimenes_flujos), inline = TRUE))),
          fluidRow(caja(ancho = 6, plotlyOutput("g_altas_bajas", height = "320px")),
                   caja(ancho = 6, plotlyOutput("g_saldo", height = "320px")))
        ),

        # ── PRESTACIONES ─────────────────────────────────────────────
        tabItem("prestaciones",
          fluidRow(column(4, radioButtons("prest_modo", "Mostrar las cifras como:", inline = FALSE,
                                          choices = c("Personas beneficiarias", "% sobre el total de prestaciones")))),
          fluidRow(valueBoxOutput("kpi_prest_total", 4), valueBoxOutput("kpi_prest_contr", 2),
                   valueBoxOutput("kpi_prest_subs", 2), valueBoxOutput("kpi_prest_rai", 2),
                   valueBoxOutput("kpi_prest_agr", 2)),
          fluidRow(caja(ancho = 6, plotlyOutput("g_prest_estructura", height = "320px")),
                   caja(ancho = 6, plotlyOutput("g_prest_cobertura", height = "320px"))),
          seccion("Personas beneficiarias por tipo"),
          fluidRow(caja(plotlyOutput("g_prest_paneles", height = "420px"))),
        ),

        # ── COMPARATIVA ──────────────────────────────────────────────
        tabItem("comparativa",
          fluidRow(
            column(5, selectizeInput("cmp_terr", "Territorios:", choices = opciones_territorio(),
                                     multiple = TRUE, options = list(maxItems = 8))),
            column(3, selectInput("cmp_ind", "Indicador:", choices = opciones_indicadores(), selected = "paro")),
            column(4, radioButtons("cmp_met", "Mostrar como:", inline = TRUE,
                                   c("Índice (primer mes = 100)", "Variación interanual", "Valor")))
          ),
          fluidRow(caja(plotlyOutput("g_comparativa", height = "420px"))),
          fluidRow(caja(DTOutput("t_comparativa"))),
          nota("Para comparar territorios de distinto tamaño usa el índice o la variación interanual.")
        ),

        # ── DATOS ────────────────────────────────────────────────────
        tabItem("datos",
          fluidRow(
            column(4, selectizeInput("dat_terr", "Territorios:", choices = opciones_territorio(), multiple = TRUE)),
            column(5, selectizeInput("dat_ind", "Indicadores:", choices = opciones_indicadores(), multiple = TRUE,
                                     selected = c("afiliacion", "paro", "contratos", "temporalidad"))),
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

  # ── Recarga de datos cuando termina la actualización en segundo plano ──
  version_datos <- reactivePoll(
    5000, session,
    checkFunc = function() if (file.exists(ruta_panel)) file.mtime(ruta_panel) else NA,
    valueFunc = function() { cargar_datos(); Sys.time() }
  )
  estado <- reactive({ invalidateLater(3000); estado_bg() })

  observeEvent(version_datos(), {
    nuevas <- periodos_disponibles()
    actual <- isolate(input$periodo)
    sel <- if (is.null(actual) || !actual %in% nuevas || actual == opciones_periodo[1]) nuevas[1] else actual
    if (!identical(nuevas, opciones_periodo)) {
      opciones_periodo <<- nuevas
      updateSelectInput(session, "periodo", choices = nuevas, selected = sel)
      showNotification(paste("Datos actualizados hasta", names(nuevas)[1]), type = "message", duration = 8)
    }
  }, ignoreInit = TRUE)

  output$aviso_actualizacion <- renderUI({
    if (estado() != "en_curso") return(NULL)
    tags$div(class = "alert alert-info", style = "margin-bottom:10px;", icon("rotate"),
             " Comprobando si hay datos nuevos de TGSS y SEPE. Si los hay, la página se actualizará sola en uno o dos minutos.")
  })
  output$fecha_datos <- renderUI({
    version_datos()
    tagList("Datos actualizados: ", format(datos$actualizado, "%d/%m/%Y %H:%M"))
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
  comp   <- reactive(req(input$comparacion))
  ids_tc <- reactive(unique(c(terr(), comp())))
  hay_comp <- reactive(comp() != terr())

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
    maquetar(p, titulo, fechas = d$periodo, formato_y = if (dec == 0) ",.0f" else ",.1f")
  }
  # Volúmenes: el territorio en el eje izquierdo y la comparación (puntos) en el
  # derecho, cada uno con su escala, para que ninguna serie parezca plana
  nivel_tc <- function(ind, titulo, color = col_afil) {
    d <- s1(terr(), ind); if (!nrow(d)) return(grafico_vacio())
    p <- plot_ly() |> linea(d, nombre_terr(terr()), color)
    con_comp <- hay_comp()
    if (con_comp) p <- p |> linea(s1(comp(), ind), nombre_terr(comp()), col_comp, dash = "dot", eje = "y2")
    p <- maquetar(p, titulo, fechas = d$periodo,
                  eje_y = if (con_comp) nombre_terr(terr()) else "")
    if (con_comp) p <- p |> layout(
      yaxis2 = list(overlaying = "y", side = "right", title = nombre_terr(comp()), tickformat = ",.0f",
                    showgrid = FALSE, zeroline = FALSE),
      margin = list(t = 50, l = 70, r = 70, b = 40))
    p
  }
  # Barras de variación del territorio + línea de puntos de la comparación
  barras_var <- function(ind, tipo = c("a", "m"), titulo) {
    tipo <- match.arg(tipo)
    col <- if (es_ratio(ind) || info_ind(ind)$tipo == "saldo") paste0("var_", tipo, "_abs") else paste0("var_", tipo, "_pct")
    suf <- if (grepl("pct", col)) " %" else if (es_ratio(ind)) " pp" else ""
    dt <- s1(terr(), ind, col)
    if (!nrow(dt)) return(grafico_vacio())
    p <- plot_ly() |>
      add_trace(data = dt, x = ~periodo, y = ~y, type = "bar", name = nombre_terr(terr()),
                marker = list(color = color_variacion(dt$y, info_ind(ind)$sentido)),
                hovertemplate = paste0(nombre_terr(terr()), ": %{y:,.2f}", suf, "<extra></extra>"))
    if (hay_comp() && suf != "") {
      p <- p |> linea(s1(comp(), ind, col), nombre_terr(comp()), col_comp, dec = 2, dash = "dot", sufijo = suf)
    }
    maquetar(p, titulo, fechas = dt$periodo, eje_y = trimws(suf), formato_y = if (grepl("pct|pp", suf)) ",.1f" else ",.0f")
  }
  paneles_ind <- function(inds, nombres, colores = paleta, ncol = 2, id = terr()) {
    paneles(setNames(lapply(inds, function(i) s1(id, i)), nombres), colores = colores, ncol = ncol)
  }
  # Barras de variación interanual por grupos, territorio frente a comparación
  barras_grupos <- function(grupos, titulo, sentido = 1) {
    d <- panel |> filter(id %in% ids_tc(), indicador %in% names(grupos), periodo == per()) |>
      mutate(grupo = factor(grupos[indicador], levels = grupos))
    if (!nrow(d)) return(grafico_vacio())
    p <- plot_ly()
    for (i in ids_tc()) {
      dd <- d |> filter(id == i)
      p <- p |> add_bars(data = dd, x = ~grupo, y = ~var_a_pct, name = nombre_terr(i),
                         marker = list(color = if (i == terr()) col_afil else "#BDBDBD"),
                         text = fmt_signo(dd$var_a_pct, 1, " %"), textposition = "outside", cliponaxis = FALSE,
                         hovertemplate = paste0(nombre_terr(i), ": %{y:,.2f} %<extra></extra>"))
    }
    maquetar(p, titulo, eje_y = "%", formato_y = ",.1f") |>
      layout(barmode = "group", hovermode = "x unified", margin = list(t = 70, b = 50))
  }

  # ── KPI ──────────────────────────────────────────────────────────
  kpi <- function(ind, icono, etiqueta = NULL, extra = NULL, id = terr()) {
    cat <- info_ind(ind)
    r   <- dato(id, ind, per())
    etiqueta <- etiqueta %||% cat$etiqueta
    pendiente <- FALSE
    if (is.null(r)) {
      r <- dato_ult(id, ind, per())
      pendiente <- !is.null(r)
    }
    if (is.null(r)) {
      return(valueBox("s/d", HTML(paste0("<b>", etiqueta, "</b><br>Sin dato para ", mes_largo(per()))),
                      icon = icon(icono), color = "light-blue"))
    }
    ratio <- cat$tipo == "ratio"
    linea_var <- function(abs, pct) {
      if (ratio) fmt_signo(abs, 2, " pp")
      else if (cat$tipo == "saldo") fmt_signo(abs, 0)
      else paste0(fmt_signo(abs, 0), " · ", fmt_signo(pct, 2, " %"))
    }
    valor <- paste0(fmt_num(r$valor, cat$dec), if (ratio && grepl("%", cat$etiqueta)) " %" else "")
    sub <- paste0(if (pendiente) paste0("<span style='background:rgba(0,0,0,.18);padding:1px 6px;border-radius:3px;'><b>Datos de ",
                                        mes_corto_ref(r$periodo, per()), "</b></span><br>"),
                  "<b>", etiqueta, "</b><br>Mes: ", linea_var(r$var_m_abs, r$var_m_pct),
                  "<br>Año: ", linea_var(r$var_a_abs, r$var_a_pct),
                  if (length(extra)) paste0("<br>", paste(extra, collapse = "<br>")))
    ref <- if (cat$tipo == "saldo") r$valor else r$var_a_abs
    color <- if (pendiente) "yellow" else if (cat$sentido == 0 || is.na(ref)) "light-blue" else if (ref * cat$sentido >= 0) "green" else "red"
    valueBox(valor, HTML(sub), icon = icon(if (pendiente) "hourglass-half" else icono), color = color)
  }
  extra_pct <- function(ind, texto) {
    d <- dato(terr(), ind, per()) %||% dato_ult(terr(), ind, per())
    if (is.null(d)) NULL else paste0(texto, fmt_num(d$valor, 1), " %",
                                     if (d$periodo < per()) paste0(" (", str_mes(d$periodo), ")"))
  }

  output$kpi_afil      <- renderValueBox(kpi("afiliacion", "users", "Afiliación media"))
  output$kpi_paro      <- renderValueBox(kpi("paro", "user-minus", "Paro registrado"))
  output$kpi_paro_muj  <- renderValueBox(kpi("paro_mujeres", "venus", "Paro registrado · Mujeres",
                                             extra = extra_pct("peso_mujeres_paro", "Peso en el paro: ")))
  output$kpi_contratos <- renderValueBox(kpi("contratos", "file-signature", extra = extra_pct("temporalidad", "Temporales: ")))
  output$kpi_afil_ext  <- renderValueBox(kpi("afil_extranjera", "globe",
                                             extra = extra_pct("peso_extranjeros_afil", "Peso en la afiliación: ")))
  output$kpi_paro_ext  <- renderValueBox(kpi("paro_extranjeros", "globe", "Paro registrado · Extranjeros/as",
                                             extra = extra_pct("peso_extranjeros_paro", "Peso en el paro: ")))
  output$kpi_saldo     <- renderValueBox(kpi("saldo_altas_bajas", "right-left"))
  output$kpi_prest     <- renderValueBox(kpi("prestaciones", "hand-holding-heart",
                                             extra = extra_pct("peso_contributiva", "Contributivas: ")))

  # ── Lectura automática ───────────────────────────────────────────
  output$lectura <- renderUI({
    t <- terr(); cmp <- comp(); m <- per()
    verbo <- function(x, sube, baja) if (is.na(x)) "" else if (x >= 0) sube else baja
    frases <- list()
    a <- dato(t, "afiliacion", m)
    if (!is.null(a)) {
      frases$afil <- paste0(
        "En ", mes_largo(m), ", la afiliación media a la Seguridad Social ", en_terr(t), " se sitúa en ",
        fmt_num(a$valor), " personas. ",
        if (!is.na(a$var_m_abs)) paste0("Respecto al mes anterior ", verbo(a$var_m_abs, "aumenta", "disminuye"),
                                         " en ", fmt_num(abs(a$var_m_abs)), " personas, un ", fmt_num(abs(a$var_m_pct), 2), " %. "),
        if (!is.na(a$var_a_abs)) paste0("En el último año ", verbo(a$var_a_abs, "crece", "cae"), " en ",
                                         fmt_num(abs(a$var_a_abs)), " personas, un ", fmt_num(abs(a$var_a_pct), 2), " %."))
    }
    pa <- dato(t, "paro", m)
    if (!is.null(pa)) {
      pm <- dato(t, "peso_mujeres_paro", m); pe <- dato(t, "peso_extranjeros_paro", m)
      frases$paro <- paste0(
        "El paro registrado alcanza a ", fmt_num(pa$valor), " personas. ",
        if (!is.na(pa$var_m_abs)) paste0("En el mes ", verbo(pa$var_m_abs, "sube", "baja"), " en ",
                                          fmt_num(abs(pa$var_m_abs)), " personas, un ", fmt_num(abs(pa$var_m_pct), 2), " %. "),
        if (!is.na(pa$var_a_abs)) paste0("En el último año ", verbo(pa$var_a_abs, "sube", "baja"), " en ",
                                          fmt_num(abs(pa$var_a_abs)), " personas, un ", fmt_num(abs(pa$var_a_pct), 2), " %. "),
        if (!is.null(pm)) paste0("Las mujeres son el ", fmt_num(pm$valor, 1), " % de la población en paro"),
        if (!is.null(pm) && !is.null(pe)) paste0(" y las personas extranjeras, el ", fmt_num(pe$valor, 1), " %."),
        if (!is.null(pm) && is.null(pe)) ".")
    }
    ae <- dato_ult(t, "afil_extranjera", m); pe_a <- if (!is.null(ae)) dato(t, "peso_extranjeros_afil", ae$periodo)
    if (!is.null(ae) && !is.na(ae$var_a_abs)) {
      frases$ext <- paste0(
        "La afiliación de personas extranjeras", if (ae$periodo < m) paste0(" (último dato, ", mes_largo(ae$periodo), ")"),
        " es de ", fmt_num(ae$valor), " personas, ", fmt_num(abs(ae$var_a_abs)), " ",
        verbo(ae$var_a_abs, "más", "menos"), " que hace un año, un ", fmt_num(abs(ae$var_a_pct), 2), " %",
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
          "Como referencia, ", en_terr(cmp), " la afiliación varía un ", fmt_signo(ac$var_a_pct, 2, " %"),
          " interanual y el paro un ", fmt_signo(pc$var_a_pct, 2, " %"), ". ",
          if (ev_a == ev_p) paste0("Por tanto, ", en_terr(t), " tanto la afiliación como el paro evolucionan ", ev_a,
                                   " que ", en_terr(cmp), ".")
          else paste0("Por tanto, ", en_terr(t), " la afiliación evoluciona ", ev_a, " que ", en_terr(cmp),
                      ", mientras que el paro evoluciona ", ev_p, "."))
      }
    }
    if (!length(frases)) return(tags$p("Sin datos para este mes y territorio."))
    tagList(lapply(frases, tags$p))
  })

  # ── RESUMEN: gráficos ────────────────────────────────────────────
  output$g_res_afil <- renderPlotly({
    nivel_tc("afiliacion", "Afiliación media", col_afil)
  })
  output$g_res_paro <- renderPlotly({
    nivel_tc("paro", "Paro registrado", col_paro)
  })
  output$g_res_va_afil <- renderPlotly(barras_var("afiliacion", "a", "Afiliación · variación interanual (%)"))
  output$g_res_va_paro <- renderPlotly(barras_var("paro", "a", "Paro registrado · variación interanual (%)"))

  # ── EVOLUCIÓN ────────────────────────────────────────────────────
  output$g_evo_nivel <- renderPlotly({
    ind <- input$evo_ind
    if (es_ratio(ind)) return(lineas_tc(ind, etiqueta_ind(ind)))
    nivel_tc(ind, etiqueta_ind(ind))
  })
  output$g_evo_vm <- renderPlotly(barras_var(input$evo_ind, "m", "Variación mensual"))
  output$g_evo_va <- renderPlotly(barras_var(input$evo_ind, "a", "Variación interanual"))

  # ── MAPAS ────────────────────────────────────────────────────────
  # En volúmenes no se ofrece «Valor»
  observeEvent(input$map_ind, {
    opciones <- if (es_ratio(input$map_ind)) c("Variación interanual", "Variación mensual", "Valor")
                else c("Variación interanual", "Variación mensual")
    sel <- if (isolate(input$map_med) %in% opciones) isolate(input$map_med) else opciones[1]
    updateRadioButtons(session, "map_med", choices = opciones, selected = sel, inline = TRUE)
  })

  datos_mapa <- reactive({
    ind <- req(input$map_ind); med <- req(input$map_med); nivel <- input$map_nivel
    ratio <- es_ratio(ind)
    col <- switch(med, "Valor" = "valor",
                  "Variación interanual" = if (ratio) "var_a_abs" else "var_a_pct",
                  "Variación mensual" = if (ratio) "var_m_abs" else "var_m_pct")
    ids <- territorios$id[territorios$nivel == if (nivel == "ccaa") "Comunidad autónoma" else "Provincia"]
    d <- panel |> filter(id %in% c(ids, "ES"), indicador == ind, periodo == per()) |>
      transmute(id, v = .data[[col]])
    list(d = d |> filter(id != "ES"), es = d$v[d$id == "ES"][1], col = col, ind = ind, nivel = nivel,
         sufijo = if (col == "valor") " %" else if (ratio) " pp" else " %",
         divergente = col != "valor", sentido = info_ind(ind)$sentido,
         titulo = paste0(etiqueta_ind(ind), " · ", tolower(med), " · ", etiqueta_mes(per())))
  })

  output$g_mapa <- renderPlotly({
    m <- datos_mapa()
    resaltar <- if (m$nivel == "ccaa") {
      if (startsWith(terr(), "PR")) territorios$padre[territorios$id == terr()] else terr()
    } else terr()
    mapa_territorios(geo, m$nivel, m$d, sentido = m$sentido, divergente = m$divergente,
                     dec = if (m$col == "valor") 1 else 2, sufijo = m$sufijo,
                     resaltar = resaltar, valor_es = m$es, titulo = m$titulo)
  })

  output$ranking_ui <- renderUI(plotlyOutput("g_ranking", height = if (input$map_nivel == "prov") "980px" else "600px"))

  output$g_ranking <- renderPlotly({
    m <- datos_mapa()
    d <- bind_rows(m$d, tibble(id = "ES", v = m$es)) |> filter(!is.na(v)) |>
      mutate(nombre = nombre_terr(id)) |> arrange(v)
    if (!nrow(d)) return(grafico_vacio())
    colores <- if (m$divergente) color_variacion(d$v, m$sentido) else rep(col_afil, nrow(d))
    colores[d$id == "ES"] <- "#9E9E9E"
    colores[d$id == terr()] <- "#212121"
    plot_ly(d, x = ~v, y = ~factor(nombre, levels = nombre), type = "bar", orientation = "h",
            marker = list(color = colores),
            text = paste0(fmt_num(d$v, 2), m$sufijo), textposition = "outside", cliponaxis = FALSE,
            textfont = list(size = if (m$nivel == "prov") 9 else 11),
            hovertemplate = paste0("%{y}: %{x:,.2f}", m$sufijo, "<extra></extra>")) |>
      maquetar("Ranking") |>
      layout(yaxis = list(title = "", tickfont = list(size = if (m$nivel == "prov") 9 else 11)),
             xaxis = list(title = "", tickformat = ",.1f"), hovermode = "closest", margin = list(l = 150, r = 60))
  })

  # ── AFILIACIÓN ───────────────────────────────────────────────────
  output$g_afil_sexo <- renderPlotly({
    dm <- s1(terr(), "afil_mujeres"); dh <- s1(terr(), "afil_hombres")
    if (!nrow(dm)) return(grafico_vacio())
    plot_ly() |> linea(dm, "Mujeres", "#8E44AD") |> linea(dh, "Hombres", "#16A085") |>
      maquetar(paste("Afiliación por sexo ·", nombre_terr(terr())), fechas = dm$periodo)
  })
  output$g_afil_peso_mujeres <- renderPlotly(lineas_tc("peso_mujeres_afil", "Peso de las mujeres en la afiliación (%)"))
  output$g_afil_regimen <- renderPlotly(paneles_ind(c("afil_general", "afil_autonomos"),
                                                    c("Régimen General", "Autónomos/as"), c(col_afil, "#F39C12")))
  output$g_afil_peso_autonomos <- renderPlotly(lineas_tc("peso_autonomos_afil", "Peso de autónomos/as en la afiliación (%)"))
  output$g_afil_var_grupos <- renderPlotly(barras_grupos(
    c(afiliacion = "Total", afil_mujeres = "Mujeres", afil_hombres = "Hombres", afil_general = "R. General",
      afil_autonomos = "Autónomos/as", afil_extranjera = "Extranjeros/as"),
    paste("Afiliación · variación interanual (%) ·", etiqueta_mes(per()))))

  # ── AFILIACIÓN EXTRANJERA ────────────────────────────────────────
  # Se publica a mitad de mes: su mes de referencia puede ir uno por detrás
  per_ext <- reactive({
    r <- dato_ult("ES", "afil_extranjera", per())
    if (is.null(r)) per() else r$periodo
  })
  # Series que aún no tienen el mes elegido (cada una se publica en una fecha)
  pendientes <- reactive({
    series <- c(afiliacion = "la afiliación", paro = "el paro registrado", afil_extranjera = "la afiliación extranjera",
                contratos = "los contratos", altas = "las altas y bajas", prestaciones = "las prestaciones")
    ult <- vapply(names(series), function(i) { r <- dato_ult("ES", i, per()); if (is.null(r)) NA_real_ else as.numeric(r$periodo) }, 0)
    ult <- as.Date(ult, origin = "1970-01-01")
    atras <- !is.na(ult) & ult < per()
    if (!any(atras)) return(NULL)
    data.frame(serie = series[atras], ultimo = ult[atras])
  })
  output$aviso_resumen <- renderUI({
    pd <- pendientes(); if (is.null(pd)) return(NULL)
    tags$div(class = "alert alert-warning", style = "margin-bottom:12px; font-size:15px;",
             icon("hourglass-half"), tags$b(" Datos de ", mes_largo(per()), " pendientes de publicar: "),
             paste0(pd$serie, " (se muestra ", vapply(pd$ultimo, mes_largo, ""), ")", collapse = "; "), ". ",
             "Las tarjetas en amarillo llevan un mes de retraso.")
  })

  output$aviso_ext <- renderUI({
    if (per_ext() >= per()) return(NULL)
    tags$div(class = "alert alert-warning", style = "margin-bottom:12px; font-size:15px;",
             icon("hourglass-half"), tags$b(" La afiliación extranjera de ", mes_largo(per()), " aún no se ha publicado"),
             " (la Seguridad Social la publica hacia mitad de mes). Se muestran los datos de ",
             tags$b(mes_largo(per_ext())), ".")
  })

  output$kpi_ext_afil  <- renderValueBox(kpi("afil_extranjera", "earth-europe", "Afiliación extranjera"))
  output$kpi_ext_peso  <- renderValueBox(kpi("peso_extranjeros_afil", "percent", "Peso sobre la afiliación total"))
  output$kpi_ext_ue    <- renderValueBox(kpi("afil_ext_ue", "flag", "Unión Europea"))
  output$kpi_ext_no_ue <- renderValueBox(kpi("afil_ext_no_ue", "globe", "Fuera de la UE"))

  # Si el último dato es anterior al mes elegido, el eje llega hasta ese mes
  # y una franja lo marca como «sin publicar»
  marca_pendiente <- function(p) {
    if (per_ext() >= per()) return(p)
    pendientes <- seq(per_ext(), per(), by = "month")[-1]
    # Fechas con datos en el gráfico (para mantener las marcas del eje)
    xs <- unlist(lapply(plotly_build(p)$x$data, function(t) as.character(t$x)))
    con_datos <- as.Date(unique(xs[grepl("^\\d{4}-\\d{2}-\\d{2}", xs)]))
    if (!length(con_datos)) return(p)
    ex <- eje_meses(c(con_datos, pendientes))
    ini <- format(min(pendientes) - 15); fin <- format(max(pendientes) + 25)
    p |> layout(
      xaxis = c(ex, list(range = c(format(min(con_datos) - 20), fin))),
      shapes = list(list(type = "rect", xref = "x", yref = "paper", x0 = ini, x1 = fin, y0 = 0, y1 = 1,
                         fillcolor = "rgba(243,156,18,0.18)", line = list(color = "rgba(243,156,18,0.9)", dash = "dot"))),
      annotations = list(list(x = format(max(pendientes)), y = 1, xref = "x", yref = "paper", yanchor = "bottom",
                              xanchor = "right", showarrow = FALSE,
                              text = paste0("<b>", tools::toTitleCase(mes_corto_ref(max(pendientes), per())), " sin publicar</b>"),
                              font = list(color = "#B9770E", size = 12))),
      margin = list(t = 60))
  }
  output$g_ext_serie <- renderPlotly({
    nivel_tc("afil_extranjera", "Afiliación extranjera", "#16A085") |> marca_pendiente()
  })
  output$g_ext_va <- renderPlotly(barras_var("afil_extranjera", "a", "Afiliación extranjera · variación interanual (%)") |> marca_pendiente())
  output$g_ext_peso <- renderPlotly(lineas_tc("peso_extranjeros_afil", "Peso de la afiliación extranjera (%)") |> marca_pendiente())
  output$g_ext_peso_mujeres <- renderPlotly(lineas_tc("peso_mujeres_afil_ext", "Peso de las mujeres en la afiliación extranjera (%)") |> marca_pendiente())
  output$g_ext_origen <- renderPlotly(paneles_ind(c("afil_ext_ue", "afil_ext_no_ue"),
                                                  c("Unión Europea", "Fuera de la UE"), c("#2E86C1", "#CA6F1E")))

  # Ranking acotado al ámbito, como en tu app: España → CCAA; CCAA o provincia → provincias de su CCAA
  ranking_ambito <- function(ind, col, titulo, sufijo, dec = 2) {
    ccaa <- if (startsWith(terr(), "PR")) territorios$padre[territorios$id == terr()] else terr()
    ids <- if (terr() == "ES") territorios$id[territorios$nivel == "Comunidad autónoma"]
           else territorios$id[territorios$padre %in% ccaa & territorios$nivel == "Provincia"]
    ambito <- if (terr() == "ES") "ES" else ccaa
    d <- panel |> filter(id %in% c(ids, ambito), indicador == ind, periodo == per_ext()) |>
      transmute(id, v = .data[[col]]) |> filter(!is.na(v)) |>
      mutate(nombre = ifelse(id == ambito, toupper(nombre_terr(id)), nombre_terr(id))) |> arrange(v)
    if (!nrow(d)) return(grafico_vacio())
    colores <- ifelse(d$id == terr(), col_paro, ifelse(d$id == ambito, "#424242", "#BDBDBD"))
    plot_ly(d, x = ~v, y = ~factor(nombre, levels = nombre), type = "bar", orientation = "h",
            marker = list(color = colores), text = paste0(fmt_num(d$v, dec), sufijo), textposition = "outside",
            cliponaxis = FALSE, hovertemplate = paste0("%{y}: %{x:,.", dec, "f}", sufijo, "<extra></extra>")) |>
      maquetar(paste0(titulo, " · ", etiqueta_mes(per_ext()))) |>
      layout(yaxis = list(title = ""), xaxis = list(title = "", tickformat = ",.1f"),
             hovermode = "closest", margin = list(l = 150, r = 60))
  }
  output$g_ext_rank_var  <- renderPlotly(ranking_ambito("afil_extranjera", "var_a_pct", "Variación interanual (%)", " %"))
  output$g_ext_rank_peso <- renderPlotly(ranking_ambito("peso_extranjeros_afil", "valor", "Peso sobre la afiliación total (%)", " %", 1))

  # Secciones de actividad
  output$g_ext_secciones <- renderPlotly({
    if (is.null(secciones) || !nrow(secciones)) return(grafico_vacio("Sin datos por sección"))
    regs <- if (input$sec_reg == "todos") c("general", "autonomos") else input$sec_reg
    agrega <- function(p) secciones |> filter(id == terr(), periodo == p, regimen %in% regs) |>
      group_by(seccion) |> summarise(extranjera = sum(extranjera, na.rm = TRUE), total = sum(total, na.rm = TRUE), .groups = "drop")
    d <- agrega(per_ext())
    if (!nrow(d) || all(d$extranjera == 0)) return(grafico_vacio("Sin datos por sección para este mes (desde 2022)"))
    # Base de la variación: hace un año si la CNAE es la misma; si no, el primer
    # mes de la CNAE vigente (enero de 2026). Nunca se mezclan clasificaciones.
    base <- per_ext() %m-% months(12)
    if (cnae_de(base) != cnae_de(per_ext())) base <- max(base, cambio_cnae)
    d <- d |> left_join(filter(etiquetas_secciones, cnae == cnae_de(per_ext())) |> select(-cnae), by = "seccion") |>
      left_join(agrega(base) |> select(seccion, ext_ant = extranjera), by = "seccion") |>
      mutate(peso = 100 * extranjera / total,
             var_a = if (base < per_ext()) 100 * (extranjera / ext_ant - 1) else NA_real_) |>
      filter(extranjera > 0)
    vista <- input$sec_vista
    sub <- paste0(nombre_terr(terr()), " · ", etiqueta_mes(per_ext()))

    if (vista == "Gráfico circular") {
      d <- arrange(d, desc(extranjera))
      return(plot_ly(d, labels = ~etiqueta_seccion, values = ~extranjera, type = "pie", sort = FALSE,
                     textinfo = "percent", textposition = "inside", insidetextorientation = "radial",
                     marker = list(colors = colorRampPalette(c(col_paro, "#F5B7B1", "#BDBDBD", "#5D6D7E"))(nrow(d))),
                     hovertemplate = "%{label}<br>%{value:,.0f} personas (%{percent})<extra></extra>") |>
               layout(title = list(text = paste("Afiliación extranjera por sección ·", sub), x = 0.01, xanchor = "left",
                                   font = list(size = 15)),
                      separators = ",.", legend = list(orientation = "v", font = list(size = 11)), margin = list(t = 50)) |>
               config(displayModeBar = FALSE))
    }
    col <- switch(vista, "Personas afiliadas" = "extranjera", "Peso en la sección (%)" = "peso", "Variación interanual (%)" = "var_a")
    suf <- if (col == "extranjera") "" else " %"; dec <- if (col == "extranjera") 0 else 1
    d <- d |> filter(!is.na(.data[[col]]), is.finite(.data[[col]])) |> arrange(.data[[col]])
    colores <- if (col == "var_a") color_variacion(d[[col]], 1) else rep(if (col == "peso") "#16A085" else col_paro, nrow(d))
    titulo <- switch(col, extranjera = "Personas extranjeras afiliadas por sección",
                     peso = "Peso de las personas extranjeras en cada sección (%)",
                     var_a = if (base == per_ext() %m-% months(12)) "Variación interanual de la afiliación extranjera por sección (%)"
                             else paste0("Variación desde ", mes_largo(base), " de la afiliación extranjera por sección (%)"))
    if (col == "var_a" && !nrow(d)) return(grafico_vacio(paste0(
      "Sin variación por sección en ", mes_largo(per_ext()), ": es el primer mes con la CNAE-2025 y no se compara con la CNAE-2009")))
    aviso_cnae <- list(list(
      text = paste0("Secciones según la ", cnae_de(per_ext()),
                    if (col == "var_a" && base != per_ext() %m-% months(12))
                      ". No se compara con 2025, que usa la CNAE-2009: la variación se mide desde el primer mes con la CNAE-2025."),
      x = 0, xref = "paper", xanchor = "left", y = -0.08, yref = "paper", showarrow = FALSE,
      font = list(size = 12, color = "#666")))
    plot_ly(d, x = d[[col]], y = ~factor(etiqueta_seccion, levels = etiqueta_seccion), type = "bar", orientation = "h",
            marker = list(color = colores), text = paste0(fmt_num(d[[col]], dec), suf), textposition = "outside",
            cliponaxis = FALSE,
            customdata = paste0(fmt_num(d$extranjera), " de ", fmt_num(d$total), " personas afiliadas"),
            hovertemplate = paste0("%{y}: %{x:,.", dec, "f}", suf, "<br>%{customdata}<extra></extra>")) |>
      maquetar(paste(titulo, "·", sub)) |>
      layout(yaxis = list(title = ""), xaxis = list(title = "", tickformat = if (dec == 0) ",.0f" else ",.1f"),
             hovermode = "closest", margin = list(l = 260, r = 70, b = 60), annotations = aviso_cnae)
  })

  # ── PERFIL DEL PARO ──────────────────────────────────────────────
  output$g_paro_sexo <- renderPlotly({
    dm <- s1(terr(), "paro_mujeres"); dh <- s1(terr(), "paro_hombres")
    if (!nrow(dm)) return(grafico_vacio())
    plot_ly() |> linea(dm, "Mujeres", "#8E44AD") |> linea(dh, "Hombres", "#16A085") |>
      maquetar(paste("Paro registrado por sexo ·", nombre_terr(terr())), fechas = dm$periodo)
  })
  output$g_paro_peso_mujeres <- renderPlotly(lineas_tc("peso_mujeres_paro", "Peso de las mujeres en el paro (%)"))
  output$g_paro_edad <- renderPlotly(paneles_ind(c("paro_menores25", "paro_25ymas"),
                                                 c("Menores de 25 años", "25 años y más"), c("#F39C12", col_afil)))
  output$g_paro_peso_menores <- renderPlotly(lineas_tc("peso_menores25_paro", "Peso de menores de 25 años en el paro (%)"))
  output$g_paro_nac <- renderPlotly(paneles_ind(c("paro_espanoles", "paro_extranjeros"),
                                                c("Españoles/as", "Extranjeros/as"), c(col_afil, "#16A085")))
  output$g_paro_peso_ext <- renderPlotly(lineas_tc("peso_extranjeros_paro", "Peso de extranjeros/as en el paro (%)"))
  output$g_paro_origen <- renderPlotly({
    id_o <- if (startsWith(terr(), "PR")) territorios$padre[territorios$id == terr()] else terr()
    p <- paneles_ind(c("paro_ext_comunitario", "paro_ext_extracomunitario"),
                     c("País comunitario", "País extracomunitario"), c("#2E86C1", "#CA6F1E"), id = id_o)
    p |> layout(title = list(text = paste("Paro extranjero por zona de origen ·", nombre_terr(id_o)),
                             x = 0.01, xanchor = "left", font = list(size = 15)),
                margin = list(t = 70))
  })
  output$g_paro_var_grupos <- renderPlotly(barras_grupos(
    c(paro = "Total", paro_mujeres = "Mujeres", paro_hombres = "Hombres", paro_menores25 = "Menores de 25",
      paro_25ymas = "25 y más", paro_espanoles = "Españoles/as", paro_extranjeros = "Extranjeros/as"),
    paste("Paro registrado · variación interanual (%) ·", etiqueta_mes(per()))))

  # ── SECTORES ─────────────────────────────────────────────────────
  sectores <- tibble::tibble(
    sector = c("Agricultura", "Industria", "Construcción", "Servicios", "Sin empleo anterior"),
    afil   = c("afil_sector_agricultura", "afil_sector_industria", "afil_sector_construccion", "afil_sector_servicios", NA),
    paro   = c("paro_agricultura", "paro_industria", "paro_construccion", "paro_servicios", "paro_sin_empleo")
  )
  output$g_sect_var <- renderPlotly({
    base <- per() %m-% months(12)
    if (cnae_de(base) != cnae_de(per())) base <- max(base, cambio_cnae)
    if (base == per()) return(grafico_vacio(paste0("Sin variación por sector en ", mes_largo(per()),
                                                   ": es el primer mes con la CNAE-2025 y no se compara con la CNAE-2009")))
    d0 <- panel |> filter(id == terr(), periodo == base); d <- panel |> filter(id == terr(), periodo == per())
    v <- function(inds) 100 * (d$valor[match(inds, d$indicador)] / d0$valor[match(inds, d0$indicador)] - 1)
    s <- sectores |> mutate(v_afil = v(afil), v_paro = v(paro))
    if (all(is.na(c(s$v_afil, s$v_paro)))) return(grafico_vacio())
    titulo_var <- if (base == per() %m-% months(12)) "Variación interanual por sector · " else
      paste0("Variación desde ", mes_largo(base), " por sector (CNAE-2025) · ")
    plot_ly(s, x = ~sector) |>
      add_bars(y = ~v_afil, name = "Afiliación", marker = list(color = col_afil),
               text = fmt_signo(s$v_afil, 1, " %"), textposition = "outside", cliponaxis = FALSE,
               hovertemplate = "Afiliación: %{y:,.2f} %<extra></extra>") |>
      add_bars(y = ~v_paro, name = "Paro registrado", marker = list(color = col_paro),
               text = fmt_signo(s$v_paro, 1, " %"), textposition = "outside", cliponaxis = FALSE,
               hovertemplate = "Paro: %{y:,.2f} %<extra></extra>") |>
      maquetar(paste0(titulo_var, etiqueta_mes(per())), eje_y = "%", formato_y = ",.1f") |>
      layout(xaxis = list(title = "", categoryorder = "array", categoryarray = sectores$sector), barmode = "group",
             yaxis = list(range = range(c(0, s$v_afil, s$v_paro), na.rm = TRUE) * c(2, 1.3)),
             margin = list(t = 70, b = 50))
  })
  output$g_sect_cuota <- renderPlotly({
    d <- panel |> filter(id %in% ids_tc(), periodo == per(), indicador %in% c(sectores$paro, "paro"))
    if (!nrow(d)) return(grafico_vacio())
    tot <- d |> filter(indicador == "paro") |> select(id, total = valor)
    d <- d |> filter(indicador != "paro") |> left_join(tot, by = "id") |>
      mutate(cuota = 100 * valor / total, sector = sectores$sector[match(indicador, sectores$paro)])
    p <- plot_ly()
    for (i in ids_tc()) {
      dd <- d |> filter(id == i)
      p <- p |> add_bars(data = dd, y = ~factor(sector, levels = rev(sectores$sector)), x = ~cuota, orientation = "h",
                         name = nombre_terr(i), marker = list(color = if (i == terr()) col_paro else "#BDBDBD"),
                         text = paste0(fmt_num(dd$cuota, 1), " %"), textposition = "outside", cliponaxis = FALSE,
                         hovertemplate = paste0(nombre_terr(i), ": %{x:,.1f} %<extra></extra>"))
    }
    maquetar(p, "Reparto del paro por sector (% del total)") |>
      layout(barmode = "group", yaxis = list(title = ""), xaxis = list(title = "", tickformat = ",.0f"),
             hovermode = "closest", margin = list(l = 130, r = 50))
  })
  output$g_sect_paro <- renderPlotly(paneles_ind(sectores$paro, sectores$sector,
                                                 unname(col_sector[sectores$sector]), ncol = 3) |> marca_cnae())
  output$g_sect_afil <- renderPlotly(paneles_ind(na.omit(sectores$afil), sectores$sector[1:4],
                                                 unname(col_sector[sectores$sector[1:4]]), ncol = 2) |> marca_cnae())

  # ── CONTRATOS ────────────────────────────────────────────────────
  output$kpi_contr_total <- renderValueBox(kpi("contratos", "file-signature", "Contratos registrados"))
  output$kpi_contr_indef <- renderValueBox(kpi("contratos_indefinidos", "file-contract",
                                               extra = extra_pct("peso_indefinidos", "Sobre el total: ")))
  output$kpi_contr_temp  <- renderValueBox(kpi("contratos_temporales", "file-lines",
                                               extra = extra_pct("temporalidad", "Sobre el total: ")))
  output$g_contratos <- renderPlotly({
    di <- s1(terr(), "contratos_indefinidos"); dt <- s1(terr(), "contratos_temporales")
    if (!nrow(di)) return(grafico_vacio())
    plot_ly() |> barras(di, "Indefinidos", "#2CA25F") |> barras(dt, "Temporales", "#FD8D3C") |>
      maquetar(paste("Contratos registrados ·", nombre_terr(terr())), fechas = di$periodo) |>
      layout(barmode = "stack")
  })
  output$g_peso_indef <- renderPlotly(lineas_tc("peso_indefinidos", "Contratos indefinidos sobre el total (%)"))

  # ── ALTAS Y BAJAS ────────────────────────────────────────────────
  flujos <- reactive({
    regs <- req(input$flu_reg)
    d <- serie_v(terr(), c(paste0("altas_", regs), paste0("bajas_", regs)))
    if (!nrow(d)) return(tibble::tibble(periodo = as.Date(character()), altas = numeric(), bajas = numeric(), saldo = numeric()))
    d |> mutate(tipo = sub("_.*", "", indicador)) |>
      group_by(periodo, tipo) |> summarise(valor = sum(valor), .groups = "drop") |>
      pivot_wider(names_from = tipo, values_from = valor) |> mutate(saldo = altas - bajas)
  })
  output$g_altas_bajas <- renderPlotly({
    d <- flujos(); if (!nrow(d)) return(grafico_vacio("Sin datos de altas y bajas"))
    plot_ly() |> linea(transmute(d, periodo, y = altas), "Altas", col_bueno) |>
      linea(transmute(d, periodo, y = bajas), "Bajas", col_malo) |>
      maquetar("Altas y bajas en afiliación", fechas = d$periodo)
  })
  output$g_saldo <- renderPlotly({
    d <- flujos(); if (!nrow(d)) return(grafico_vacio("Sin datos de altas y bajas"))
    plot_ly(d, x = ~periodo, y = ~saldo, type = "bar", marker = list(color = color_variacion(d$saldo, 1)),
            hovertemplate = "Saldo: %{y:,.0f}<extra></extra>") |>
      maquetar("Saldo altas − bajas", fechas = d$periodo)
  })

  # ── PRESTACIONES ─────────────────────────────────────────────────
  tipos_prest <- c(prest_contributiva = "Contributiva", prest_subsidio = "Subsidio",
                   prest_rai = "RAI", prest_agraria = "Subsidio agrario")
  col_prest <- c("#1F5A96", "#6BAED6", "#F39C12", "#90C057")
  kpi_prest <- function(ind, etiqueta, icono) {
    modo <- input$prest_modo
    if (modo == "Personas beneficiarias") return(kpi(ind, icono, etiqueta))
    r <- dato(terr(), ind, per())
    den <- dato(terr(), "prestaciones", per())
    if (is.null(r) || is.null(den)) return(valueBox("s/d", etiqueta, icon = icon(icono), color = "light-blue"))
    valueBox(paste0(fmt_num(100 * r$valor / den$valor, 1), " %"),
             HTML(paste0("<b>", etiqueta, "</b><br>", modo)), icon = icon(icono), color = "light-blue")
  }
  output$kpi_prest_total <- renderValueBox(kpi_prest("prestaciones", "Total personas beneficiarias", "hand-holding-heart"))
  output$kpi_prest_contr <- renderValueBox(kpi_prest("prest_contributiva", "Contributiva", "coins"))
  output$kpi_prest_subs  <- renderValueBox(kpi_prest("prest_subsidio", "Subsidio", "hand-holding-dollar"))
  output$kpi_prest_rai   <- renderValueBox(kpi_prest("prest_rai", "RAI", "life-ring"))
  output$kpi_prest_agr   <- renderValueBox(kpi_prest("prest_agraria", "Subsidio agrario", "wheat-awn"))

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
  output$g_prest_paneles <- renderPlotly(paneles_ind(names(tipos_prest), unname(tipos_prest), col_prest, ncol = 2))

  # ── COMPARATIVA ──────────────────────────────────────────────────
  datos_cmp <- reactive({
    ids <- req(input$cmp_terr); ind <- input$cmp_ind; met <- input$cmp_met
    serie_v(ids, ind) |>
      group_by(id) |> arrange(periodo, .by_group = TRUE) |>
      mutate(y = switch(met,
                        "Índice (primer mes = 100)" = 100 * valor / first(valor),
                        "Variación interanual" = if (es_ratio(ind)) var_a_abs else var_a_pct,
                        valor)) |>
      ungroup() |> filter(!is.na(y))
  })
  output$g_comparativa <- renderPlotly({
    d <- datos_cmp(); if (!nrow(d)) return(grafico_vacio())
    ind <- input$cmp_ind
    dec <- if (input$cmp_met == "Valor") info_ind(ind)$dec else 2
    p <- plot_ly(); ids <- input$cmp_terr
    for (k in seq_along(ids)) {
      p <- p |> linea(d |> filter(id == ids[k]) |> select(periodo, y), nombre_terr(ids[k]), paleta[k], dec = dec)
    }
    maquetar(p, paste0(etiqueta_ind(ind), " · ", input$cmp_met), fechas = d$periodo,
             formato_y = if (dec == 0) ",.0f" else ",.1f")
  })
  output$t_comparativa <- renderDT({
    ind <- input$cmp_ind; dec <- info_ind(ind)$dec; ratio <- es_ratio(ind)
    d <- panel |> filter(id %in% req(input$cmp_terr), indicador == ind, periodo == per())
    if (!nrow(d)) return(datatable(data.frame(Mensaje = "Sin datos")))
    tabla <- d |>
      transmute(Territorio = nombre_terr(id), Valor = fmt_num(valor, dec),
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
      filtro_mes() |>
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
      formatRound(c("Valor", "Var. mensual", "Var. interanual", "Var. mensual (%)", "Var. interanual (%)"),
                  digits = 2, mark = ".", dec.mark = ",")
  })
  output$dat_xlsx <- downloadHandler(
    filename = function() paste0("empleo_paro_", format(per(), "%Y%m"), ".xlsx"),
    content = function(file) writexl::write_xlsx(datos_tabla(), file))
  output$dat_csv <- downloadHandler(
    filename = function() paste0("empleo_paro_", format(per(), "%Y%m"), ".csv"),
    content = function(file) utils::write.csv2(datos_tabla(), file, row.names = FALSE, fileEncoding = "UTF-8"))

  output$notas <- renderUI({
    version_datos()
    disp <- datos$disponibilidad |>
      filter(indicador %in% c("afiliacion", "afil_mujeres", "afil_extranjera", "afil_sector_servicios", "paro",
                              "paro_extranjeros", "paro_ext_comunitario", "contratos", "altas", "prestaciones")) |>
      mutate(txt = paste0(etiqueta_ind(indicador), ": de ", mes_largo(desde), " a ", mes_largo(hasta)))
    tagList(
      tags$ul(
        tags$li(tags$b("Afiliación por sector: "),
                "Régimen General (con los sistemas especiales agrario y de hogar) y Autónomos. Quedan fuera Mar y Carbón. ",
                "Las secciones de actividad se agrupan en cuatro grandes sectores."),
        tags$li(tags$b("Cambio de CNAE: "),
                "hasta diciembre de 2025 la actividad se clasifica con la CNAE-2009 y desde enero de 2026 con la CNAE-2025. ",
                "Nunca se comparan periodos con clasificaciones distintas: en sectores y secciones no hay variación interanual en 2026 ",
                "y, en su lugar, se mide la variación desde enero de 2026. El SEPE adaptó sus tablas a la CNAE-2025 desde marzo de 2026."),
        tags$li(tags$b("Paro de personas extranjeras: "),
                "por provincia (total) y por comunidad autónoma (país comunitario o extracomunitario)."),
        tags$li(tags$b("Agregación: "),
                "todo se calcula por provincia (código INE) y se suma a comunidad y España. Si falta alguna provincia ",
                "en un mes, el total de ese territorio queda vacío para no publicar cifras incompletas."),
        tags$li(tags$b("Variaciones: "), "en tasas y porcentajes, en puntos (pp).")
      ),
      tags$p(tags$b("Disponibilidad de las series (España):")),
      tags$ul(lapply(disp$txt, tags$li))
    )
  })
}

shinyApp(ui, server)
