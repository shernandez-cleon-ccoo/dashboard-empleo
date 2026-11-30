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

ultimos_meses_panel <- function(ruta_panel) {
  if (!file.exists(ruta_panel)) return(as.Date(c(NA, NA)))
  disp <- readRDS(ruta_panel)$disponibilidad
  disp$hasta[match(c("afiliacion", "paro"), disp$indicador)]
}

#' TRUE si no hay panel, o si le falta el último mes que ya debería estar
#' publicado y no se ha intentado en las últimas `horas_entre_intentos` horas.
panel_necesita_actualizar <- function(ruta_panel = "data/panel.rds", horas_entre_intentos = 6) {
  if (!file.exists(ruta_panel)) return(TRUE)
  ultimos <- ultimos_meses_panel(ruta_panel)
  if (!anyNA(ultimos) && min(ultimos) >= mes_esperado()) return(FALSE)
  marca <- file.path(dirname(ruta_panel), "ultimo_intento.txt")
  if (!file.exists(marca)) return(TRUE)
  horas <- as.numeric(difftime(Sys.time(), file.mtime(marca), units = "hours"))
  horas >= horas_entre_intentos
}

#' Descarga lo que falte y regenera el panel.
#' Si ya hay panel y el SEPE aún no ha publicado el mes esperado, no
#' descarga nada (evita bajar los Excel de la TGSS para nada a primeros de mes).
actualizar_panel <- function(ruta_panel = "data/panel.rds") {
  suppressPackageStartupMessages({
    library(dplyr); library(tidyr); library(purrr); library(readxl)
    library(httr); library(lubridate); library(stringi)
  })
  dir.create(dirname(ruta_panel), showWarnings = FALSE, recursive = TRUE)
  on.exit(writeLines(format(Sys.time()), file.path(dirname(ruta_panel), "ultimo_intento.txt")), add = TRUE)

  source("config_fuentes.R", encoding = "UTF-8")
  for (f in c("R/territorios.R", "R/carga_ss.R", "R/carga_sepe.R", "R/panel.R")) source(f, encoding = "UTF-8")

  if (file.exists(ruta_panel) && !sepe_publicado(mes_esperado())) {
    message("Los datos de ", format(mes_esperado(), "%m/%Y"), " aún no están publicados. Nada que hacer.")
    return(invisible(NULL))
  }

  anio_actual <- format(Sys.Date(), "%Y")
  ss_afil <- cargar_ss_afiliacion(forzar = anio_actual)
  ss_ab   <- cargar_ss_altas_bajas(forzar = anio_actual)
  sepe    <- cargar_sepe()

  resultado <- construir_panel(list(ss_afil, ss_ab, sepe))
  tmp <- paste0(ruta_panel, ".tmp")
  saveRDS(c(resultado, list(actualizado = Sys.time())), tmp)
  file.rename(tmp, ruta_panel)   # la app nunca lee un fichero a medio escribir
  # Mes completo más reciente (afiliación y paro). Lo usa GitHub Actions
  # para saber, sin abrir R, si hace falta actualizar.
  ultimo <- min(resultado$disponibilidad$hasta[resultado$disponibilidad$indicador %in% c("afiliacion", "paro")])
  writeLines(format(ultimo, "%Y-%m"), file.path(dirname(ruta_panel), "ultimo_mes.txt"))
  message("✔ Panel guardado en ", ruta_panel, " · último mes completo: ", format(ultimo, "%Y-%m"))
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
