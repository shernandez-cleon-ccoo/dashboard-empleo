# Diagnóstico temporal: estructura de la tabla de afiliación por tipo de contrato
suppressPackageStartupMessages({library(dplyr); library(readxl)})
source("config_fuentes.R"); source("R/territorios.R")
for (anio in c("2022", "2024", "2025", "2026")) {
  f <- tempfile(fileext = ".xlsx"); descargar(urls_ss_afiliacion[[anio]], f)
  cat("\n=====", anio, "=====\nHojas:", paste(excel_sheets(f), collapse = " | "), "\n")
  hoja <- if (anio >= "2025") "Tabla_9" else "DATOS PEST9"
  if (!hoja %in% excel_sheets(f)) { cat("NO EXISTE", hoja, "\n"); next }
  d <- read_excel(f, sheet = hoja) |> limpiar_nombres()
  cat("Columnas:", paste(names(d), collapse = ", "), "\n"); print(head(as.data.frame(d), 3))
  for (cc in names(d)) if (is.character(d[[cc]]) && n_distinct(d[[cc]]) < 40) cat(cc, ":", paste(unique(d[[cc]]), collapse = " | "), "\n")
  p <- max(d$periodo)
  cat("Periodo máx:", as.character(p), "\n")
  x <- d |> filter(periodo == p, provincia %in% c(5, 9, 24, 34, 37, 40, 42, 47, 49))
  num <- names(d)[sapply(d, is.numeric)]
  cat("Suma CyL saldos:", sum(x$saldos), "\n")
  grp <- setdiff(names(d)[sapply(d, is.character)], c("periodo"))
  if (length(grp)) print(as.data.frame(x |> group_by(across(all_of(grp))) |> summarise(s = sum(saldos), .groups = "drop")))
}
