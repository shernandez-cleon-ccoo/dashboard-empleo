suppressPackageStartupMessages({library(dplyr); library(readxl); library(purrr)})
source("config_fuentes.R"); for (f in c("R/territorios.R","R/carga_sepe.R")) source(f)
dir <- tempfile(); dir.create(dir)
meses <- seq(as.Date("2012-01-01"), as.Date("2021-12-01"), by = "month")
res <- map_dfr(meses, function(m) {
  url <- url_sepe(m); xls <- file.path(dir, basename(url))
  ok <- descargar(url, xls, verificar_ssl = FALSE)
  if (!ok) return(tibble(mes = format(m, "%Y-%m"), descarga = FALSE))
  hojas <- excel_sheets(xls)
  r <- tryCatch(parsear_sepe(xls, m), error = function(e) NULL)
  cob <- if (is.null(r)) tibble() else r |> filter(!is.na(valor)) |> group_by(indicador) |>
    summarise(n = n_distinct(coalesce(as.character(cod_prov), id)), .groups = "drop")
  tibble(mes = format(m, "%Y-%m"), descarga = TRUE,
         hojas_faltan = paste(setdiff(map_chr(hojas_sepe, "hoja"), hojas), collapse = ","),
         indicadores = nrow(cob), paro_prov = sum(cob$n[grepl("^paro_[hm]_", cob$indicador)]) / 4,
         incompletos = paste(cob$indicador[cob$n < ifelse(grepl("ext_(comunitario|extracomunitario)", cob$indicador), 19, 52)], collapse = ","),
         paro_total = if (is.null(r)) NA else sum(r$valor[grepl("^paro_[hm]_", r$indicador)], na.rm = TRUE))
})
options(width = 250); print(as.data.frame(res))
# Primeras filas de la PAG 35 de un fichero antiguo para comparar estructura
f <- file.path(dir, basename(url_sepe(as.Date("2014-06-01"))))
if (file.exists(f)) { cat("\nHojas 2014-06:", paste(excel_sheets(f), collapse=" | "), "\n")
  for (h in intersect(c("PAG 35","PAG 41","PAG 31","PAG 73"), excel_sheets(f))) { cat("\n--", h, "\n")
    print(as.data.frame(read_excel(f, sheet = h, col_names = FALSE, col_types = "text", .name_repair = "minimal"))[1:14, 1:min(14, ncol(read_excel(f, sheet=h, col_names=FALSE, .name_repair="minimal")))]) } }
