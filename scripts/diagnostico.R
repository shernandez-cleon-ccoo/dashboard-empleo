suppressPackageStartupMessages({library(dplyr); library(readxl); library(purrr)})
source("config_fuentes.R"); for (f in c("R/territorios.R","R/carga_sepe.R")) source(f)
options(width = 230)
dir <- tempfile(); dir.create(dir)
titulos <- function(xls) for (h in excel_sheets(xls)) {
  d <- tryCatch(read_excel(xls, sheet = h, range = "A1:H8", col_names = FALSE, col_types = "text", .name_repair = "minimal"), error = function(e) NULL)
  tit <- if (is.null(d)) "" else paste(na.omit(unlist(lapply(seq_len(nrow(d)), function(i) na.omit(unlist(d[i, ]))))), collapse = " · ")
  cat(sprintf("  %-8s %s\n", h, substr(tit, 1, 150))) }
for (m in as.Date(c("2012-06-01", "2016-06-01", "2020-06-01"))) {
  m <- as.Date(m, origin = "1970-01-01"); url <- url_sepe(m); xls <- file.path(dir, basename(url))
  descargar(url, xls, verificar_ssl = FALSE)
  cat("\n=====", format(m, "%Y-%m"), "\n")
  r <- tryCatch(parsear_sepe(xls, m), error = function(e) NULL)
  if (!is.null(r)) print(r |> filter(!is.na(valor)) |> count(indicador, name = "territorios") |> as.data.frame())
  titulos(xls)
}
r <- httr::GET(url_sepe(as.Date("2020-01-01")), httr::config(ssl_verifypeer = FALSE), httr::user_agent("Mozilla/5.0"))
cat("\n2020-01:", url_sepe(as.Date("2020-01-01")), "HTTP", httr::status_code(r), " bytes:", length(httr::content(r, "raw")), "\n")
