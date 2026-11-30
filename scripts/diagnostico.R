suppressPackageStartupMessages({library(dplyr); library(readxl)})
source("config_fuentes.R"); for (f in c("R/territorios.R","R/carga_sepe.R")) source(f)
options(width = 250)
dir <- tempfile(); dir.create(dir)
ver <- function(m, claves, filas = 1:12, extra = NULL) {
  m <- as.Date(m); url <- url_sepe(m); xls <- file.path(dir, basename(url)); descargar(url, xls, verificar_ssl = FALSE)
  tit <- titulos_hojas(xls)
  for (k in claves) {
    cfg <- hojas_sepe[[k]]; h <- names(tit)[grepl(cfg$titulo, tit, fixed = TRUE)][1]
    d <- as.data.frame(read_excel(xls, sheet = h, range = "A1:Z200", col_names = FALSE, col_types = "text", .name_repair = "minimal"))
    names(d) <- paste0("c", seq_len(ncol(d)))
    d[] <- lapply(d, function(x) substr(x, 1, 12))
    fil <- if (k == "paro_extranjeros_ccaa") { i <- which(grepl("COMUNIDADES", toupper(d$c2)) | grepl("COMUNIDADES", toupper(d$c3)))[1]; if (is.na(i)) 25:45 else (i - 2):(i + 8) } else filas
    cat("\n=====", format(m, "%Y-%m"), k, "→ hoja", h, "\n"); print(d[fil, 1:min(24, ncol(d))])
  }
}
ver("2012-06-01", c("paro_sexo_edad", "paro_sectores", "prestaciones", "paro_extranjeros_ccaa", "contratos_indef"))
ver("2016-06-01", c("prestaciones", "paro_extranjeros_ccaa"))
ver("2026-06-01", c("prestaciones", "paro_extranjeros_ccaa", "paro_sexo_edad"))
