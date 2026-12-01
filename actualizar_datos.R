# ══════════════════════════════════════════════════════════════════════
#  ACTUALIZAR DATOS A MANO
#  No es imprescindible: la app busca datos nuevos sola al arrancar.
#  Úsalo antes de subir cambios a GitHub, para que data/panel.rds y la
#  caché data_raw/ vayan al día y la app arranque sin descargar nada.
# ══════════════════════════════════════════════════════════════════════

# Situarse en la carpeta del proyecto si se ejecuta con source() desde RStudio
if (!file.exists("config_fuentes.R") && requireNamespace("rstudioapi", quietly = TRUE) &&
    rstudioapi::isAvailable()) {
  setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
}

source("R/actualizacion.R", encoding = "UTF-8")
resultado <- actualizar_panel("data/panel.rds", forzar = Sys.getenv("FORZAR") == "true")

if (!is.null(resultado)) print(resultado$disponibilidad |>
        dplyr::filter(indicador %in% c("afiliacion", "afil_extranjera", "afil_rg_servicios", "paro",
                                       "contratos", "altas", "prestaciones")),
      n = Inf)
