suppressPackageStartupMessages({library(dplyr); library(readxl)})
source("config_fuentes.R"); for (f in c("R/territorios.R","R/carga_ss.R")) source(f)
for (anio in names(urls_ss_altas_bajas)) {
  f <- tempfile(fileext = ".xls")
  ok <- descargar(urls_ss_altas_bajas[[anio]], f, forzar = TRUE)
  cat("\n=====", anio, "descarga:", ok, " tamaño:", file.size(f), "\n")
  if (!ok) next
  h <- excel_sheets(f); cat("Hojas:", paste(head(h, 20), collapse = " | "), "\n")
  hh <- h[grepl("\\d{4}", h)][1]; if (is.na(hh)) hh <- h[1]
  cat("-- Hoja", hh, "filas 1-12 --\n")
  print(as.data.frame(read_excel(f, sheet = hh, range = "A1:L12", col_names = FALSE, col_types = "text", .name_repair = "minimal")))
  cat("-- filas 66-82 --\n")
  print(as.data.frame(read_excel(f, sheet = hh, range = "A66:L82", col_names = FALSE, col_types = "text", .name_repair = "minimal")))
  r <- tryCatch(parsear_altas_bajas(f), error = function(e) conditionMessage(e))
  cat("parsear_altas_bajas:", if (is.character(r)) r else paste(nrow(r), "filas,", n_distinct(r$periodo), "meses"), "\n")
}
