# ══════════════════════════════════════════════════════════════════════
#  CARGA DE TABLAS DE LA SEGURIDAD SOCIAL EN PXWEB (datos abiertos)
#  Consultas guardadas que siempre devuelven la serie completa hasta el
#  último mes publicado, en CSV (Windows-1252, separador ";", decimal ".").
#   · Afiliación media por edad y sexo (todos los regímenes)
#   · Régimen General por tipo de contrato, jornada y sexo
#   · Sistema Especial Agrario: activos e inactivos
#  Salida: tibble largo  periodo | cod_prov | indicador | valor
# ══════════════════════════════════════════════════════════════════════

#' Lee el CSV de una consulta PXWeb. La primera línea es el título y la segunda está vacía.
leer_csv_pxweb <- function(path) {
  txt <- iconv(readLines(path, encoding = "latin1", warn = FALSE), from = "latin1", to = "UTF-8")
  cab <- grep('^"Periodo";', txt)[1]
  if (is.na(cab)) stop("no encuentro la cabecera «Periodo»")
  d <- utils::read.table(text = txt[cab:length(txt)], sep = ";", dec = ".", header = TRUE, quote = "\"",
                         check.names = FALSE, colClasses = "character", na.strings = c("", "..", "-"), fill = TRUE)
  d$periodo <- as.Date(paste0(substr(d$Periodo, 1, 4), "-", substr(d$Periodo, 5, 6), "-01"))
  d$cod_prov <- cod_prov_desde(sub("^\\d+\\.\\s*", "", d$Provincia))
  d <- d[!is.na(d$periodo) & !is.na(d$cod_prov) & d$periodo >= as.Date("2012-01-01"), ]
  for (c in setdiff(names(d), c("Periodo", "Provincia", "periodo", "cod_prov"))) d[[c]] <- suppressWarnings(as.numeric(d[[c]]))
  d
}

#' Suma columnas cuyo nombre cumple un patrón (todas deben existir; si no, error claro)
suma_cols <- function(d, patrones) {
  cols <- unlist(lapply(patrones, function(p) grep(p, names(d), value = TRUE, ignore.case = TRUE)))
  if (length(cols) < length(patrones)) stop("faltan columnas: ", paste(patrones, collapse = " | "))
  rowSums(as.matrix(d[, unique(cols), drop = FALSE]))
}

largo <- function(d, lista) {
  dplyr::bind_rows(lapply(names(lista), function(ind)
    tibble::tibble(periodo = d$periodo, cod_prov = d$cod_prov, indicador = ind, valor = lista[[ind]])))
}

procesar_pxweb_edad <- function(path) {
  d <- leer_csv_pxweb(path)
  largo(d, list(
    afil_menores25 = suma_cols(d, c("^Entre 16 y 19 a.os Total Sexo$", "^Entre 20 y 24 a.os Total Sexo$")),
    afil_25_54     = suma_cols(d, paste0("^Entre ", c(25, 30, 35, 40, 45, 50), " y ", c(29, 34, 39, 44, 49, 54), " a.os Total Sexo$")),
    afil_55ymas    = suma_cols(d, c("^Entre 55 y 59 a.os Total Sexo$", "^Entre 60 y 64 a.os Total Sexo$", "^M.s de 64 a.os Total Sexo$")),
    afil_edad_total = suma_cols(d, "^Total Edad Total Sexo$")))
}

procesar_pxweb_jornada <- function(path) {
  d <- leer_csv_pxweb(path)
  largo(d, list(
    afil_rg_completa          = suma_cols(d, c("^INDEFINIDO-T\\. Completo Total Sexo$", "^TEMPORAL-T\\. Completo Total Sexo$")),
    afil_rg_parcial           = suma_cols(d, c("^INDEFINIDO-T\\. Parcial Total Sexo$", "^TEMPORAL-T\\. Parcial Total Sexo$")),
    afil_rg_completa_mujeres  = suma_cols(d, c("^INDEFINIDO-T\\. Completo Mujer$", "^TEMPORAL-T\\. Completo Mujer$")),
    afil_rg_parcial_mujeres   = suma_cols(d, c("^INDEFINIDO-T\\. Parcial Mujer$", "^TEMPORAL-T\\. Parcial Mujer$")),
    afil_rg_completa_hombres  = suma_cols(d, c("^INDEFINIDO-T\\. Completo Var.n$", "^TEMPORAL-T\\. Completo Var.n$")),
    afil_rg_parcial_hombres   = suma_cols(d, c("^INDEFINIDO-T\\. Parcial Var.n$", "^TEMPORAL-T\\. Parcial Var.n$"))))
}

procesar_pxweb_sea <- function(path) {
  d <- leer_csv_pxweb(path)
  largo(d, list(afil_sea_activos   = suma_cols(d, "^Activos.*Total Sexo$"),
                afil_sea_inactivos = suma_cols(d, "^Inactivos.*Total Sexo$")))
}

#' Descarga las tres tablas (siempre: cada consulta trae la serie entera) y las
#' procesa. Si una descarga falla, se usa la última versión guardada en caché.
cargar_ss_pxweb <- function(forzar = TRUE) {
  dir <- file.path("data_raw", "pxweb"); dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  procesos <- list(edad = procesar_pxweb_edad, jornada = procesar_pxweb_jornada, sea = procesar_pxweb_sea)
  dplyr::bind_rows(lapply(names(urls_ss_pxweb), function(k) {
    message("· Seguridad Social (PXWeb): ", k)
    con_cache(urls_ss_pxweb[[k]], dir, paste0("pxweb_", k), ".csv", forzar = forzar, procesar = procesos[[k]])
  }))
}
