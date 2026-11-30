# ══════════════════════════════════════════════════════════════════════
#  CARGA DE DATOS DEL SEPE (ficheros de avance Av_sispe_AAMM.xls)
#  Salida: tibble largo  periodo | cod_prov | indicador | valor
#  Cada mes procesado se guarda como .rds en data_raw/sepe y no se vuelve
#  a descargar. El .xls se borra tras procesarlo.
# ══════════════════════════════════════════════════════════════════════

leer_pag_sepe <- function(path, cfg) {
  if (!cfg$hoja %in% readxl::excel_sheets(path)) return(NULL)
  suppressMessages(readxl::read_excel(path, sheet = cfg$hoja, skip = cfg$skip,
                                      col_names = FALSE, .name_repair = "minimal")) |>
    as.data.frame()
}

# Extrae columnas (por posición, como en tu app) y las pasa a formato largo.
# nivel = "prov": la columna 2 trae provincias (y CCAA, que se descartan).
# nivel = "ccaa": la columna 2 trae comunidades (dato solo autonómico).
extraer_cols <- function(df, columnas, nivel = "prov") {
  if (is.null(df) || ncol(df) < max(unlist(columnas))) return(NULL)
  if (nivel == "prov") {
    cod <- cod_prov_desde(df[[2]]); id <- NA_character_
  } else {
    id <- id_ccaa_desde(df[[2]]); cod <- NA_integer_
  }
  purrr::imap_dfr(columnas, function(pos, indicador) {
    tibble::tibble(cod_prov = cod, id = id, indicador = indicador, valor = parse_num(df[[pos]]))
  }) |>
    dplyr::filter(!is.na(cod_prov) | !is.na(id))
}

parsear_sepe <- function(path, periodo) {
  pag <- lapply(hojas_sepe, function(cfg) leer_pag_sepe(path, cfg))

  res <- dplyr::bind_rows(
    extraer_cols(pag$paro_sexo_edad, list(paro_h_menores25 = 8, paro_m_menores25 = 9,
                                          paro_h_25ymas = 12, paro_m_25ymas = 13)),
    extraer_cols(pag$paro_sectores, list(paro_agricultura = 4, paro_industria = 5,
                                         paro_construccion = 6, paro_servicios = 7,
                                         paro_sin_empleo = 8)),
    extraer_cols(pag$contratos_indef, list(contratos_indefinidos = 3)),
    extraer_cols(pag$contratos_temp,  list(contratos_temporales = 3)),
    extraer_cols(pag$prestaciones, list(prest_contributiva = 4, prest_subsidio = 6,
                                        prest_rai = 8, prest_agraria = 11)),
    extraer_cols(pag$paro_extranjeros_prov, list(paro_extranjeros = 3)),
    extraer_cols(pag$paro_extranjeros_ccaa, list(paro_ext_comunitario = 17,
                                                 paro_ext_extracomunitario = 20), nivel = "ccaa")
  )
  if (!nrow(res)) return(NULL)

  # El subsidio agrario solo existe en Andalucía y Extremadura: en el resto
  # de provincias la celda viene vacía y significa 0
  res <- res |>
    dplyr::mutate(valor = dplyr::if_else(indicador == "prest_agraria" & is.na(valor), 0, valor))

  # Control de calidad: 52 provincias o 19 comunidades por indicador
  cobertura <- res |>
    dplyr::filter(!is.na(valor)) |>
    dplyr::group_by(indicador) |>
    dplyr::summarise(n = dplyr::n_distinct(dplyr::coalesce(as.character(cod_prov), id)),
                     esperado = if (all(is.na(cod_prov))) 19 else 52, .groups = "drop")
  incompletos <- cobertura$indicador[cobertura$n < cobertura$esperado]
  if (length(incompletos)) {
    message("   ⚠ ", format(periodo, "%Y-%m"), ": territorios incompletos en ",
            paste(incompletos, collapse = ", "), " (¿cambió la estructura de la hoja?)")
  }

  res |>
    dplyr::mutate(periodo = periodo) |>
    quitar_duplicados(cod_prov, id, indicador)
}

dir_cache_sepe <- "data_raw/sepe"

#' ¿Ha publicado ya el SEPE el fichero de ese mes? (deja el .xls en caché)
sepe_publicado <- function(mes, dir_cache = dir_cache_sepe) {
  dir.create(dir_cache, showWarnings = FALSE, recursive = TRUE)
  url <- url_sepe(mes)
  file.exists(file.path(dir_cache, sub("\\.xls$", paste0("_", version_cache, ".rds"), basename(url)))) ||
    descargar(url, file.path(dir_cache, basename(url)), verificar_ssl = FALSE)
}

cargar_sepe <- function(desde = sepe_desde, hasta = Sys.Date(), dir_cache = dir_cache_sepe) {
  dir.create(dir_cache, showWarnings = FALSE, recursive = TRUE)
  meses <- seq(lubridate::floor_date(desde, "month"),
               lubridate::floor_date(hasta, "month"), by = "month")

  message("▶ SEPE · ", length(meses), " meses")
  purrr::map_dfr(meses, function(m) {
    url  <- url_sepe(m)
    xls  <- file.path(dir_cache, basename(url))
    rds  <- sub("\\.xls$", paste0("_", version_cache, ".rds"), xls)
    if (file.exists(rds)) return(readRDS(rds))
    # El SEPE tiene problemas con la cadena de certificados: como en tu app
    if (!descargar(url, xls, verificar_ssl = FALSE)) return(NULL)
    out <- tryCatch(parsear_sepe(xls, m), error = function(e) {
      message("   ✖ ", basename(xls), ": ", conditionMessage(e)); NULL
    })
    if (!is.null(out)) { saveRDS(out, rds); unlink(xls) }
    out
  })
}
