# ─────────────────────────────────────────────────────────────────────
# Seguridad Social · Altas y bajas por regímenes, CC.AA. y provincias
#
# Un Excel por año (el del año en curso cambia de nombre cada mes, p. ej.
# «…Gen-10-2026.xls»), con una pestaña por mes. Los enlaces se leen cada vez
# de la página de la Seguridad Social, así que no hay que tocar nada a mano.
#
# Cada pestaña tiene dos bloques de provincias:
#   · Régimen General (sin S.E.) | S.E. Agrario | S.E. Hogar
#   · Autónomos | Mar | Carbón
# y, por régimen: situación a fin del mes anterior | altas | bajas | situación a fin de mes.
# Cada bloque empieza en «DIRECCIONES PROVINCIALES» y acaba en «T O T A L»; desde
# 2026 se intercalan filas «TOTAL <comunidad>», que se descartan (las comunidades
# se calculan sumando provincias, como el resto del panel).
#
# Indicadores: altas_<reg>, bajas_<reg>, fin_<reg>, con
# reg ∈ general, agrario, hogar, autonomos, mar, carbon
# ─────────────────────────────────────────────────────────────────────

enlaces_altas_bajas <- function() {
  r <- tryCatch(httr::GET(pagina_ss_altas_bajas, httr::user_agent("Mozilla/5.0"), httr::timeout(60)),
                error = function(e) NULL)
  if (is.null(r) || httr::status_code(r) != 200) return(NULL)
  html <- httr::content(r, "text", encoding = "UTF-8")
  hrefs <- regmatches(html, gregexpr('href="[^"]+\\.xlsx?[^"]*"', html))[[1]]
  hrefs <- gsub("&amp;", "&", sub('^href="', "", sub('"$', "", hrefs)))
  hrefs <- unique(hrefs[grepl("altas\\+y\\+bajas", hrefs, ignore.case = TRUE)])
  if (!length(hrefs)) return(NULL)
  u <- sub("&CONVERT_TO.*$", "", ifelse(startsWith(hrefs, "/"), paste0("https://www.seg-social.es", hrefs), hrefs))
  # Año del fichero: el último número de 4 cifras del nombre (…Año+2022, …Gen-2024, …Gen-10-2026)
  anio <- vapply(utils::URLdecode(u), function(x) {
    b <- basename(sub("\\?.*$", "", x)); n <- regmatches(b, gregexpr("20\\d{2}", b))[[1]]
    if (length(n)) tail(n, 1) else NA_character_
  }, character(1))
  ok <- !is.na(anio)
  stats::setNames(as.list(u[ok]), anio[ok])
}

periodo_desde_hoja <- function(hoja, anio) {
  if (grepl("^\\d{2}[-_]\\d{4}$", hoja)) return(normalizar_periodo(sub("_", "-", hoja)))
  meses <- c("Enero", "Febrero", "Marzo", "Abril", "Mayo", "Junio", "Julio",
             "Agosto", "Septiembre", "Octubre", "Noviembre", "Diciembre")
  mes <- match(norm_txt(hoja), norm_txt(meses))
  if (is.na(mes) || is.null(anio)) return(as.Date(NA))
  as.Date(sprintf("%s-%02d-01", anio, mes))
}

parsear_altas_bajas <- function(path, anio = NULL) {
  bloques <- list(c("general", "agrario", "hogar"), c("autonomos", "mar", "carbon"))
  purrr::map_dfr(readxl::excel_sheets(path), function(h) {
    periodo <- periodo_desde_hoja(h, anio)
    if (is.na(periodo)) return(NULL)
    d <- suppressMessages(readxl::read_excel(path, sheet = h, range = "A1:M300", col_names = FALSE,
                                             col_types = "text", .name_repair = "minimal"))
    d <- as.data.frame(d)
    if (ncol(d) < 13) d[, (ncol(d) + 1):13] <- NA
    clave <- norm_txt(d[[1]])
    cab <- which(clave == "DIRECCIONESPROVINCIALES"); tot <- which(clave == "TOTAL")
    if (length(cab) < 2) { message("   ⚠ Altas y bajas, hoja '", h, "': no encuentro los dos bloques"); return(NULL) }
    purrr::map2_dfr(cab[1:2], bloques, function(ini, regs) {
      fin <- min(c(tot[tot > ini], nrow(d) + 1)) - 1
      f <- d[(ini + 1):fin, , drop = FALSE]
      f <- f[!grepl("^TOTAL", toupper(trimws(f[[1]]))), , drop = FALSE]   # «TOTAL <comunidad>»
      cod <- cod_prov_desde(f[[1]])
      purrr::imap_dfr(regs, function(reg, k) {
        c0 <- 2 + 4 * (k - 1)
        tibble::tibble(cod_prov = rep(cod, 3),
                       indicador = rep(paste0(c("altas_", "bajas_", "fin_"), reg), each = length(cod)),
                       valor = c(parse_num(f[[c0 + 1]]), parse_num(f[[c0 + 2]]), parse_num(f[[c0 + 3]])))
      })
    }) |>
      dplyr::filter(!is.na(cod_prov)) |>
      dplyr::mutate(periodo = periodo, valor = dplyr::coalesce(valor, 0))
  })
}

cargar_altas_bajas <- function(dir_cache = file.path("data_raw", "altas_bajas")) {
  dir.create(dir_cache, showWarnings = FALSE, recursive = TRUE)
  urls <- enlaces_altas_bajas()
  if (is.null(urls)) {
    aviso <- "No encuentro los ficheros de altas y bajas en la web de la Seguridad Social"
    message("⚠ ", aviso); if (nzchar(Sys.getenv("GITHUB_ACTIONS"))) cat("::warning::", aviso, "\n", sep = "")
    urls <- list()
  }
  anio_actual <- max(c(names(urls), format(Sys.Date(), "%Y")))
  res <- purrr::imap(urls, function(url, anio) {
    message("· Seguridad Social: altas y bajas ", anio)
    # El fichero del año en curso (y el anterior, por si se corrige) se descarga siempre
    con_cache(url, dir_cache, paste0("altas_bajas_", anio), ".xls",
              forzar = as.integer(anio) >= as.integer(anio_actual) - 1,
              procesar = function(p) parsear_altas_bajas(p, anio))
  })
  res <- dplyr::bind_rows(rev(Filter(Negate(is.null), res)))   # el fichero más reciente manda
  if (!nrow(res)) return(NULL)
  res |>
    dplyr::distinct(periodo, cod_prov, indicador, .keep_all = TRUE) |>
    dplyr::select(periodo, cod_prov, indicador, valor)
}
