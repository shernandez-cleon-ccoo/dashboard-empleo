suppressPackageStartupMessages({library(dplyr); library(readxl)})
source("config_fuentes.R"); for (f in c("R/territorios.R","R/carga_ss.R")) source(f)
f <- tempfile(fileext = ".xls"); descargar(urls_ss_altas_bajas[["2026"]], f, forzar = TRUE)
for (h in excel_sheets(f)[c(1, 2, 10)]) {
  a <- read_excel(f, sheet = h, range = "A1:A150", col_names = FALSE, col_types = "text", .name_repair = "minimal")[[1]]
  cod <- cod_prov_desde(a)
  cat("\n== Hoja", h, "· provincias reconocidas:", n_distinct(cod[!is.na(cod)]), "\n")
  cat("Filas con texto y su código:\n")
  idx <- which(!is.na(a) & nchar(a) < 40)
  print(data.frame(fila = idx, texto = a[idx], cod = cod[idx]), row.names = FALSE)
}
