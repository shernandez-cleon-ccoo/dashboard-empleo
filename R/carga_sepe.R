# ══════════════════════════════════════════════════════════════════════
#  CARGA DE DATOS DEL SEPE (ficheros de avance Av_sispe_AAMM.xls)
#  Salida: tibble largo  periodo | cod_prov | indicador | valor
#  Cada mes procesado se guarda como .rds en data_raw/sepe y no se vuelve
#  a descargar. El .xls se borra tras procesarlo.
# ══════════════════════════════════════════════════════════════════════

# Texto normalizado de las primeras filas de cada pestaña (para buscar títulos)
titulos_hojas <- function(path) {
  hojas <- readxl::excel_sheets(path)
  stats::setNames(vapply(hojas, function(h) {
    d <- tryCatch(suppressMessages(readxl::read_excel(path, sheet = h, range = "A1:J45", col_names = FALSE,
                                                      col_types = "text", .name_repair = "minimal")),
                  error = function(e) NULL)
    if (is.null(d)) return("")
    txt <- paste(stats::na.omit(unlist(d)), collapse = " ")
    gsub("\\s+", " ", toupper(stringi::stri_trans_general(txt, "Latin-ASCII")))
  }, ""), hojas)
}

leer_pag_sepe <- function(path, cfg, titulos) {
  hoja <- names(titulos)[grepl(cfg$titulo, titulos, fixed = TRUE)][1]
  if (is.na(hoja)) hoja <- if (cfg$hoja %in% names(titulos)) cfg$hoja else return(NULL)
  suppressMessages(readxl::read_excel(path, sheet = hoja, range = "A1:Z200", col_names = FALSE,
                                      col_types = "text", .name_repair = "minimal")) |>
    as.data.frame()
}

# Extrae columnas y las pasa a formato largo. Las posiciones se dan como en
# la versión 2026 del fichero (nombre de territorio en la columna 2) y se
# recolocan según dónde esté de verdad la columna de nombres en esa hoja.
# nivel = "prov": provincias (las filas de CCAA se descartan).
# nivel = "ccaa": comunidades (dato solo autonómico).
extraer_cols <- function(df, columnas, nivel = "prov") {
  if (is.null(df) || !nrow(df)) return(NULL)
  conv <- if (nivel == "prov") cod_prov_desde else id_ccaa_desde
  # Solo cuentan celdas con letras: la columna de códigos (1, 2, 3…) no vale
  aciertos <- vapply(df, function(col) {
    txt <- grepl("[A-Za-z]", col)
    sum(txt & !is.na(conv(ifelse(txt, col, NA))))
  }, 0)
  col_nom <- which.max(aciertos)
  if (aciertos[col_nom] < if (nivel == "prov") 40 else 15) return(NULL)
  pos <- lapply(columnas, function(p) col_nom + p - 2)
  if (max(unlist(pos)) > ncol(df)) return(NULL)
  cod <- conv(df[[col_nom]])
  purrr::imap_dfr(pos, function(p, indicador) {
    tibble::tibble(cod_prov = if (nivel == "prov") cod else NA_integer_,
                   id = if (nivel == "ccaa") cod else NA_character_,
                   indicador = indicador, valor = parse_num(df[[p]]))
  }) |>
    dplyr::filter(!is.na(cod_prov) | !is.na(id))
}

parsear_sepe <- function(path, periodo) {
  titulos <- titulos_hojas(path)
  pag <- lapply(hojas_sepe, function(cfg) leer_pag_sepe(path, cfg, titulos))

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
