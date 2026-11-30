suppressPackageStartupMessages({library(dplyr); library(readxl)})
source("config_fuentes.R"); for (f in c("R/territorios.R","R/carga_ss.R","R/carga_sepe.R")) source(f)
op <- options(width = 250)
cat("\n########## TGSS: columnas de las hojas ##########\n")
for (anio in c("2024", "2026")) {
  f <- tempfile(fileext = ".xlsx"); descargar(urls_ss_afiliacion[[anio]], f, forzar = TRUE)
  for (k in c("regimen", "actividad")) {
    d <- read_excel(f, sheet = hojas_ss[[anio]][[k]], n_max = 3000) |> limpiar_nombres()
    cat("\n--", anio, k, ":", paste(names(d), collapse = ", "), "\n")
    for (n in names(d)) if (!is.numeric(d[[n]]) && !n %in% c("periodo")) {
      u <- unique(d[[n]]); cat("   ", n, "(", length(u), "):", paste(head(u, 25), collapse = " | "), "\n") }
  }
  cat("   Hojas del fichero:", paste(excel_sheets(f), collapse = " | "), "\n")
  f2 <- tempfile(fileext = ".xlsx"); descargar(urls_ss_extranjeros[[anio]], f2, forzar = TRUE)
  cat("   Hojas extranjeros:", paste(excel_sheets(f2), collapse = " | "), "\n")
}
cat("\n########## SEPE: títulos de todas las pestañas (Av_sispe_2610) ##########\n")
f <- tempfile(fileext = ".xls"); descargar(url_sepe(as.Date("2026-10-01")), f, forzar = TRUE, verificar_ssl = FALSE)
for (h in excel_sheets(f)) {
  d <- tryCatch(read_excel(f, sheet = h, range = "A1:H7", col_names = FALSE, col_types = "text", .name_repair = "minimal"), error = function(e) NULL)
  tit <- if (is.null(d)) "" else paste(na.omit(unlist(lapply(seq_len(nrow(d)), function(i) na.omit(unlist(d[i, ]))))), collapse = " · ")
  cat(sprintf("%-8s %s\n", h, substr(tit, 1, 200)))
}
cat("\n########## SEPE PAG 31 completa (primeras 40 filas) ##########\n")
print(as.data.frame(read_excel(f, sheet = "PAG 31", range = "A1:V45", col_names = FALSE, col_types = "text", .name_repair = "minimal")))
