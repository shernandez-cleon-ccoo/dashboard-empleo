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

norm_cab <- function(x) gsub("\\s+", " ", trimws(toupper(stringi::stri_trans_general(x, "Latin-ASCII"))))

# Localiza la columna de nombres de territorio (solo cuentan celdas con letras:
# la columna de códigos 1, 2, 3… no vale) y la primera fila de datos.
localizar_territorios <- function(df, nivel) {
  conv <- if (nivel == "prov") cod_prov_desde else id_ccaa_desde
  cods <- lapply(df, function(col) { txt <- grepl("[A-Za-z]", col); ifelse(txt, conv(ifelse(txt, col, NA)), NA) })
  aciertos <- vapply(cods, function(x) sum(!is.na(x)), 0)
  col_nom <- which.max(aciertos)
  if (aciertos[col_nom] < if (nivel == "prov") 40 else 15) return(NULL)
  list(col = col_nom, cod = cods[[col_nom]], fila1 = which(!is.na(cods[[col_nom]]))[1])
}

# Texto de cabecera de cada columna: las 8 filas anteriores a la primera fila
# de datos, unidas. Así se localiza cada dato por su título y no por su
# posición, que cambia entre años (columnas vacías, columnas nuevas…).
cabeceras <- function(df, fila1) {
  filas <- max(1, fila1 - 8):(fila1 - 1)
  # Solo texto: los números de filas intermedias no forman parte del título
  vapply(df[filas, , drop = FALSE], function(x) {
    x <- stats::na.omit(x); norm_cab(paste(x[grepl("[A-Za-z]", x)], collapse = " "))
  }, "")
}
buscar_col <- function(cab, patron, desde = 1, hasta = length(cab)) {
  if (is.na(desde) || is.na(hasta) || desde > hasta) return(NA_integer_)
  r <- desde:hasta
  r[grepl(patron, cab[r])][1]
}

# Devuelve, para cada tabla, las columnas de cada indicador
columnas_tabla <- function(tabla, cab, col_nom) {
  n <- length(cab)
  switch(tabla,
    paro_sexo_edad = {
      men <- buscar_col(cab, "MENORES"); res <- buscar_col(cab, "RESTO")
      list(paro_h_menores25 = buscar_col(cab, "HOMBRES", men, res - 1),
           paro_m_menores25 = buscar_col(cab, "MUJERES", men, res - 1),
           paro_h_25ymas    = buscar_col(cab, "HOMBRES", res, n),
           paro_m_25ymas    = buscar_col(cab, "MUJERES", res, n))
    },
    paro_sectores = list(paro_agricultura = buscar_col(cab, "AGRICULTURA"), paro_industria = buscar_col(cab, "INDUSTRIA"),
                         paro_construccion = buscar_col(cab, "CONSTRUCCION"), paro_servicios = buscar_col(cab, "SERVICIOS"),
                         paro_sin_empleo = buscar_col(cab, "SIN EMPLEO")),
    contratos_indef = list(contratos_indefinidos = buscar_col(cab, "TOTAL", col_nom + 1)),
    contratos_temp  = list(contratos_temporales = buscar_col(cab, "TOTAL", col_nom + 1)),
    prestaciones = list(prest_contributiva = buscar_col(cab, "CONTRIBUTIVA"), prest_subsidio = buscar_col(cab, "^SUBSIDIO$"),
                        prest_rai = buscar_col(cab, "RENTA ACTIVA"), prest_agraria = buscar_col(cab, "EVENTUAL")),
    paro_extranjeros_prov = list(paro_extranjeros = buscar_col(cab, "TOTAL", col_nom + 1)),
    paro_extranjeros_ccaa = list(paro_ext_comunitario = buscar_col(cab, "PAIS COMUNIT"),
                                 paro_ext_extracomunitario = buscar_col(cab, "EXTRACOMUNIT"))
  )
}

extraer_tabla <- function(df, tabla) {
  if (is.null(df) || !nrow(df)) return(NULL)
  nivel <- if (tabla == "paro_extranjeros_ccaa") "ccaa" else "prov"
  t <- localizar_territorios(df, nivel)
  if (is.null(t)) return(NULL)
  cols <- columnas_tabla(tabla, cabeceras(df, t$fila1), t$col)
  cols <- cols[!is.na(unlist(cols))]
  if (!length(cols)) return(NULL)
  purrr::imap_dfr(cols, function(p, indicador) {
    tibble::tibble(cod_prov = if (nivel == "prov") t$cod else NA_integer_,
                   id = if (nivel == "ccaa") t$cod else NA_character_,
                   indicador = indicador, valor = parse_num(df[[p]]))
  }) |>
    dplyr::filter(!is.na(cod_prov) | !is.na(id))
}

parsear_sepe <- function(path, periodo) {
  titulos <- titulos_hojas(path)
  res <- purrr::imap_dfr(hojas_sepe, function(cfg, tabla) extraer_tabla(leer_pag_sepe(path, cfg, titulos), tabla))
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
    # Algún mes antiguo está publicado con otro nombre (mayúsculas o .xlsx)
    alternativas <- unique(c(url, sub("\\.xls$", ".xlsx", url), paste0(url, "0"),   # enero 2020: «.xls0»
                             sub("Av_sispe_", "AV_SISPE_", url),
                             sub("Av_sispe_", "AV_SISPE_", sub("\\.xls$", ".xlsx", url))))
    ok <- FALSE
    for (u in alternativas) {
      destino <- file.path(dir_cache, sub("\\.xls0$", ".xls", basename(u)))
      if (descargar(u, destino, verificar_ssl = FALSE)) { xls <- destino; ok <- TRUE; break }
    }
    if (!ok) { message("   ✖ SEPE ", format(m, "%Y-%m"), ": no publicado o no encontrado"); return(NULL) }
    out <- tryCatch(parsear_sepe(xls, m), error = function(e) {
      message("   ✖ ", basename(xls), ": ", conditionMessage(e)); NULL
    })
    if (!is.null(out)) { saveRDS(out, rds); unlink(xls) }
    out
  })
}
