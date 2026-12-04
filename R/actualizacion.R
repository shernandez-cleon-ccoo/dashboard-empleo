# ══════════════════════════════════════════════════════════════════════
#  ACTUALIZACIÓN AUTOMÁTICA DEL PANEL
#  · actualizar_panel(): descarga lo nuevo y guarda data/panel.rds
#  · panel_necesita_actualizar(): decide si merece la pena intentarlo
#  · lanzar_actualizacion_bg(): lo hace en segundo plano, sin bloquear la app
# ══════════════════════════════════════════════════════════════════════

#' Mes más reciente que ya debería estar publicado. TGSS y SEPE publican
#' los datos del mes M-1 en los primeros días laborables del mes M.
mes_esperado <- function(hoy = Sys.Date()) {
  seq(lubridate::floor_date(hoy, "month"), by = "-1 month", length.out = 2)[2]
}

#' Último mes de afiliación y paro y, a partir del día 10 (la afiliación
#' extranjera se publica a mitad de mes), también de la afiliación extranjera.
ultimos_meses_panel <- function(ruta_panel, hoy = Sys.Date()) {
  series <- c("afiliacion", "paro", if (as.integer(format(hoy, "%d")) >= 10) "afil_extranjera")
  if (!file.exists(ruta_panel)) return(rep(as.Date(NA), length(series)))
  disp <- readRDS(ruta_panel)$disponibilidad
  disp$hasta[match(series, disp$indicador)]
}

#' TRUE si no hay panel, o si le falta el último mes que ya debería estar
#' publicado y no se ha intentado en las últimas `horas_entre_intentos` horas.
panel_necesita_actualizar <- function(ruta_panel = "data/panel.rds", horas_entre_intentos = 0.5) {
  if (!file.exists(ruta_panel)) return(TRUE)
  ultimos <- ultimos_meses_panel(ruta_panel)
  if (!anyNA(ultimos) && min(ultimos) >= mes_esperado()) return(FALSE)
  marca <- file.path(dirname(ruta_panel), "ultimo_intento.txt")
  if (!file.exists(marca)) return(TRUE)
  horas <- as.numeric(difftime(Sys.time(), file.mtime(marca), units = "hours"))
  # En la ventana de publicación se reintenta cada 2 minutos: así un intento de
  # las 8:55 no bloquea el de las 9:01.
  if (ventana_publicacion()) horas_entre_intentos <- 2 / 60
  horas >= horas_entre_intentos
}

#' TRUE los días de publicación (2 a 7 de cada mes) de 9:00 a 10:30, hora de Madrid
ventana_publicacion <- function(ahora = Sys.time()) {
  t <- as.POSIXlt(ahora, tz = "Europe/Madrid")
  minuto <- t$hour * 60 + t$min
  t$mday %in% 2:7 && minuto >= 9 * 60 && minuto <= 10 * 60 + 30
}

#' Descarga lo que falte y regenera el panel.
#' Si ya hay panel y el SEPE aún no ha publicado el mes esperado, no
#' descarga nada (evita bajar los Excel de la TGSS para nada a primeros de mes).
actualizar_panel <- function(ruta_panel = "data/panel.rds", forzar = FALSE) {
  suppressPackageStartupMessages({
    library(dplyr); library(tidyr); library(purrr); library(readxl)
    library(httr); library(lubridate); library(stringi)
  })
  dir.create(dirname(ruta_panel), showWarnings = FALSE, recursive = TRUE)
  on.exit(writeLines(format(Sys.time()), file.path(dirname(ruta_panel), "ultimo_intento.txt")), add = TRUE)

  source("config_fuentes.R", encoding = "UTF-8")
  for (f in c("R/territorios.R", "R/secciones.R", "R/carga_ss.R", "R/carga_pxweb.R", "R/carga_sepe.R", "R/carga_historico.R", "R/panel.R")) {
    source(f, encoding = "UTF-8")
  }

  # Si el panel se hizo con otra versión del procesado (version_cache), se rehace aunque no haya mes nuevo
  version_panel <- if (file.exists(ruta_panel)) tryCatch(readRDS(ruta_panel)$version_cache, error = function(e) NULL)
  rehacer <- forzar || !identical(version_panel, version_cache)
  if (file.exists(ruta_panel) && !rehacer && !sepe_publicado(mes_esperado())) {
    message("Los datos de ", format(mes_esperado(), "%m/%Y"), " aún no están publicados. Nada que hacer.")
    return(invisible(NULL))
  }

  # Años cuyos ficheros de la TGSS hay que volver a descargar: los de los dos
  # últimos meses publicables, no el año del calendario. En enero se publican
  # los datos de diciembre, que están en el fichero del año anterior.
  ultimos <- seq(mes_esperado(), by = "-1 month", length.out = 2)
  anios <- unique(format(ultimos, "%Y"))
  for (a in setdiff(anios, names(urls_ss_afiliacion))) {
    aviso <- paste0("Falta el enlace de la TGSS para ", a, " en config_fuentes.R: la afiliación de ",
                    a, " no se puede descargar hasta añadirlo.")
    message("⚠ ", aviso)
    if (nzchar(Sys.getenv("GITHUB_ACTIONS"))) cat("::warning::", aviso, "\n", sep = "")
  }
  ss_afil <- cargar_ss_afiliacion(forzar = anios)
  ss_ab   <- cargar_ss_altas_bajas(forzar = anios)
  ss_px   <- tryCatch(cargar_ss_pxweb(), error = function(e) { message("✖ PXWeb: ", conditionMessage(e)); NULL })
  sepe    <- cargar_sepe()
  hist    <- cargar_historico()

  # El orden importa: si un mes está en los ficheros descargados y en el
  # histórico, se queda el descargado
  resultado <- construir_panel(list(ss_afil, ss_ab, ss_px, sepe, hist))
  tmp <- paste0(ruta_panel, ".tmp")
  saveRDS(c(resultado, list(actualizado = Sys.time(), version_cache = version_cache)), tmp)
  file.rename(tmp, ruta_panel)   # la app nunca lee un fichero a medio escribir
  # Fuera las cachés de versiones anteriores (si no, el repositorio y el despliegue crecen sin necesidad)
  viejas <- list.files("data_raw", "\\.rds$", recursive = TRUE, full.names = TRUE)
  unlink(viejas[!endsWith(viejas, paste0("_", version_cache, ".rds"))])
  # Último mes de cada serie principal. Lo usa GitHub Actions para saber,
  # sin abrir R, si hace falta actualizar (cada serie sale en una fecha).
  d <- resultado$disponibilidad
  hasta <- function(i) format(d$hasta[d$indicador == i][1], "%Y-%m")
  writeLines(c(paste0("afiliacion=", hasta("afiliacion")), paste0("paro=", hasta("paro")),
               paste0("afil_extranjera=", hasta("afil_extranjera"))),
             file.path(dirname(ruta_panel), "ultimos_meses.txt"))
  message("✔ Panel guardado en ", ruta_panel, " · afiliación ", hasta("afiliacion"), " · paro ", hasta("paro"),
          " · afiliación extranjera ", hasta("afil_extranjera"))
  invisible(resultado)
}

#' Lanza actualizar_panel() en un proceso R aparte. Devuelve el proceso
#' (callr) o NULL si no hace falta actualizar.
lanzar_actualizacion_bg <- function(ruta_panel = "data/panel.rds", log = "logs/actualizacion.log") {
  if (!panel_necesita_actualizar(ruta_panel)) return(NULL)
  dir.create(dirname(log), showWarnings = FALSE, recursive = TRUE)
  message("Comprobando si hay datos nuevos de TGSS y SEPE (en segundo plano)…")
  callr::r_bg(
    function(dir, ruta) {
      setwd(dir)
      source("R/actualizacion.R", encoding = "UTF-8")
      actualizar_panel(ruta)
    },
    args = list(dir = getwd(), ruta = ruta_panel),
    stdout = log, stderr = "2>&1", supervise = TRUE
  )
}
