suppressPackageStartupMessages({library(dplyr); library(readxl)})
source("config_fuentes.R"); for (f in c("R/territorios.R","R/carga_ss.R")) source(f)
options(width = 220)
hojas_act_ext <- c("2022" = "DATOS PEST12", "2024" = "DATOS PEST12", "2026" = "Tabla 2")
for (anio in names(hojas_act_ext)) {
  f <- tempfile(fileext = ".xlsx"); descargar(urls_ss_extranjeros[[anio]], f, forzar = TRUE)
  cat("\n=====", anio, "· hojas:", paste(excel_sheets(f), collapse = " | "), "\n")
  d <- read_excel(f, sheet = hojas_act_ext[[anio]]) |> limpiar_nombres()
  cat("Columnas:", paste(names(d), collapse = ", "), "\n")
  for (n in setdiff(names(d), c("periodo", "provincia", "saldos"))) {
    u <- unique(d[[n]]); cat("  ", n, "(", length(u), "):", paste(head(u, 30), collapse = " | "), "\n") }
  p <- max(d$periodo)
  col_reg <- grep("reg", names(d), value = TRUE)[1]
  cat("Periodo", p, "· total:", sum(d$saldos[d$periodo == p]), "\n")
  print(d |> filter(periodo == p) |> group_by(.data[[col_reg]]) |> summarise(s = sum(saldos)))
  e <- read_excel(f, sheet = hojas_ss[[anio]]$ext_sexo) |> limpiar_nombres()
  cat("Total hoja sexo (afil. extranjera):", sum(e$saldos[e$periodo == p]), "\n")
  print(e |> filter(periodo == p) |> group_by(.data[[grep("reg", names(e), value = TRUE)[1]]]) |> summarise(s = sum(saldos)))
}
