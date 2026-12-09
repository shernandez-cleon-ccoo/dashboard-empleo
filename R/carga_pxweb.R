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
  cab <- grep('^"Per[ií]odo";', txt)[1]
  if (is.na(cab)) stop("no encuentro la cabecera «Periodo»")
  d <- utils::read.table(text = txt[cab:length(txt)], sep = ";", dec = ".", header = TRUE, quote = "\"",
                         check.names = FALSE, colClasses = "character", na.strings = c("", "..", "-"), fill = TRUE)
  names(d)[1:2] <- c("Periodo", "Provincia")
  d$periodo <- as.Date(paste0(substr(d$Periodo, 1, 4), "-", substr(d$Periodo, 5, 6), "-01"))
  # «1. Araba/Álava»: el número es el código INE (algunas tablas escriben los nombres sin tildes)
  num <- suppressWarnings(as.integer(sub("^(\\d+)\\..*$", "\\1", d$Provincia)))
  d$cod_prov <- ifelse(!is.na(num) & num %in% 1:52, num, cod_prov_desde(d$Provincia))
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
    afil_rg_parcial_hombres   = suma_cols(d, c("^INDEFINIDO-T\\. Parcial Var.n$", "^TEMPORAL-T\\. Parcial Var.n$")),
    # Tipo de contrato (antes, tabla 9 del fichero anual)
    afil_ctr_indef_perm = suma_cols(d, c("^INDEFINIDO-T\\. Completo Total Sexo$", "^INDEFINIDO-T\\. Parcial Total Sexo$")),
    afil_ctr_fijo_disc  = suma_cols(d, "^INDEFINIDO-Fijos Discontinuos Total Sexo$"),
    afil_ctr_temporal   = suma_cols(d, c("^TEMPORAL-T\\. Completo Total Sexo$", "^TEMPORAL-T\\. Parcial Total Sexo$", "^APREND.*Total Sexo$")),
    afil_ctr_otros      = suma_cols(d, "^OTROS.*Total Sexo$"),
    afil_ctr_total      = suma_cols(d, "^TODAS LAS MODALIDADES.*Total Sexo$")))
}

procesar_pxweb_sea <- function(path) {
  d <- leer_csv_pxweb(path)
  largo(d, list(afil_sea_activos   = suma_cols(d, "^Activos.*Total Sexo$"),
                afil_sea_inactivos = suma_cols(d, "^Inactivos.*Total Sexo$")))
}

# ── Afiliación total por régimen y sexo ─────────────────────────────
# «REGIMEN GENERAL» no incluye los sistemas especiales agrario y de hogar,
# que vienen en columnas aparte.
col1 <- function(d, patron) suma_cols(d, patron)
procesar_pxweb_regimen <- function(path) {
  d <- leer_csv_pxweb(path)
  rg <- col1(d, "^REGIMEN GENERAL Total Sexo$")
  sea <- col1(d, "^R\\.G\\.\\s*\\(S\\.E\\.\\s*AGRARIO\\) Total Sexo$")
  hogar <- col1(d, "HOGAR\\) Total Sexo$")
  base <- largo(d, list(
    afiliacion     = col1(d, "^TODOS LOS REG.MENES Total Sexo$"),
    afil_mujeres   = col1(d, "^TODOS LOS REG.MENES Mujer$"),
    afil_hombres   = col1(d, "^TODOS LOS REG.MENES Var.n$"),
    afil_general   = rg + sea + hogar,
    afil_rg_sin_se = rg,
    afil_autonomos = suma_cols(d, c("AUTONOMOS \\(NO SETA\\) Total Sexo$", "AUTONOMOS \\(SETA\\) Total Sexo$")),
    afil_mar_carbon = suma_cols(d, c("MAR\\s*\\(CUENTA AJENA\\) Total Sexo$", "MAR\\s*\\(C\\. PROPIA\\) Total Sexo$", "CARBON Total Sexo$"))))
  # Sistemas especiales como «sección» A (agrario) y hogares (T con la CNAE-2009, U con la CNAE-2025)
  se <- dplyr::bind_rows(
    tibble::tibble(periodo = d$periodo, cod_prov = d$cod_prov, seccion = "A", valor = sea),
    tibble::tibble(periodo = d$periodo, cod_prov = d$cod_prov, seccion = ifelse(d$periodo >= cambio_cnae, "U", "T"), valor = hogar)) |>
    dplyr::mutate(regimen = "se", indicador = "sec_total")
  dplyr::bind_rows(base, se)
}

# ── Afiliación por sección (Régimen General sin S.E. y Autónomos) ────
#' Columnas «<régimen> <letra>. <NOMBRE DE LA SECCIÓN>» → filas por sección y régimen
filas_secciones_pxweb <- function(d, indicador, filtro_col = NULL) {
  cols <- setdiff(names(d), c("Periodo", "Provincia", "periodo", "cod_prov"))
  if (!is.null(filtro_col)) cols <- cols[grepl(filtro_col, cols)]
  m <- regmatches(cols, regexec("^(.*?)\\s*\\b([A-V])\\. ", cols))
  info <- tibble::tibble(col = cols, pre = vapply(m, function(x) if (length(x)) x[2] else NA_character_, ""),
                         letra = vapply(m, function(x) if (length(x)) x[3] else NA_character_, ""),
                         resto = sub("^.*?\\b[A-V]\\. ", "", cols))
  # El régimen puede ir delante («Régimen General A. …») o detrás («A. … REGIMEN GENERAL …»)
  info$regimen <- regimen_seccion(ifelse(grepl("GENERAL|AUTONOM", toupper(info$pre)), info$pre, info$resto))
  info$regimen[grepl("TOTAL REGIMEN|Total Regimenes", paste(info$pre, info$resto), ignore.case = TRUE)] <- NA
  info <- info[!is.na(info$letra) & !is.na(info$regimen), ]
  if (!nrow(info)) stop("no reconozco las columnas de sección")
  dplyr::bind_rows(lapply(seq_len(nrow(info)), function(i)
    tibble::tibble(periodo = d$periodo, cod_prov = d$cod_prov, seccion = info$letra[i], regimen = info$regimen[i],
                   valor = d[[info$col[i]]]))) |>
    dplyr::mutate(seccion = normalizar_seccion(seccion, periodo)) |>
    dplyr::filter(!is.na(seccion)) |>
    dplyr::group_by(periodo, cod_prov, seccion, regimen) |>
    dplyr::summarise(valor = sum(valor, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(indicador = indicador)
}
procesar_pxweb_seccion <- function(path) filas_secciones_pxweb(leer_csv_pxweb(path), "sec_total")

# ── Afiliación extranjera ────────────────────────────────────────────
procesar_pxweb_ext <- function(path) {
  d <- leer_csv_pxweb(path)
  sea <- suma_cols(d, "^SISTEMA ESPECIAL AGRARIO TOTAL SEXO TOTAL UE Y NO UE$")
  hogar <- suma_cols(d, "HOGAR TOTAL SEXO TOTAL UE Y NO UE$")
  dplyr::bind_rows(
    largo(d, list(afil_extranjera  = suma_cols(d, "^TOTAL REGIMEN TOTAL SEXO TOTAL UE Y NO UE$"),
                  afil_ext_ue      = suma_cols(d, "^TOTAL REGIMEN TOTAL SEXO UNION EUROPEA$"),
                  afil_ext_no_ue   = suma_cols(d, "^TOTAL REGIMEN TOTAL SEXO NO UNION$"),
                  afil_ext_mujeres = suma_cols(d, "^TOTAL REGIMEN Mujer TOTAL UE Y NO UE$"),
                  afil_ext_hombres = suma_cols(d, "^TOTAL REGIMEN Var.n TOTAL UE Y NO UE$"),
                  # Origen por sexo
                  afil_ext_ue_mujeres    = suma_cols(d, "^TOTAL REGIMEN Mujer UNION EUROPEA$"),
                  afil_ext_ue_hombres    = suma_cols(d, "^TOTAL REGIMEN Var.n UNION EUROPEA$"),
                  afil_ext_no_ue_mujeres = suma_cols(d, "^TOTAL REGIMEN Mujer NO UNION$"),
                  afil_ext_no_ue_hombres = suma_cols(d, "^TOTAL REGIMEN Var.n NO UNION$"),
                  # Autónomos/as (RETA, incluido el SETA)
                  afil_ext_autonomos = suma_cols(d, c("AUT.NOMOS\\(NO SETA\\) TOTAL SEXO TOTAL UE Y NO UE$",
                                                      "AUT.NOMOS\\(SETA\\) TOTAL SEXO TOTAL UE Y NO UE$")))),
    dplyr::bind_rows(
      tibble::tibble(periodo = d$periodo, cod_prov = d$cod_prov, seccion = "A", valor = sea),
      tibble::tibble(periodo = d$periodo, cod_prov = d$cod_prov, seccion = ifelse(d$periodo >= cambio_cnae, "U", "T"), valor = hogar)) |>
      dplyr::mutate(regimen = "se", indicador = "sec_ext"))
}
procesar_pxweb_ext_seccion <- function(path) {
  d <- leer_csv_pxweb(path)
  # Solo el total de UE y no UE (la tabla de la CNAE-2025 desglosa además cada origen)
  filas_secciones_pxweb(d, "sec_ext", filtro_col = "TOTAL UE Y NO UE$")
}

#' Afiliación media por país de nacionalidad, sexo y edad (solo para el total de España:
#' la Seguridad Social no publica el país por comunidad ni por provincia).
#' Salida: periodo | pais | total | mujeres | hombres | menos35 | de35a54 | mas54
#' «Total personas extranjeras» = TOTAL − España (incluye «No consta», como hace la TGSS).
procesar_pxweb_paises <- function(path) {
  txt <- iconv(readLines(path, encoding = "latin1", warn = FALSE), from = "latin1", to = "UTF-8")
  cab <- grep('^"Per[ií]odo";', txt)[1]
  if (is.na(cab)) stop("no encuentro la cabecera «Periodo»")
  d <- utils::read.table(text = txt[cab:length(txt)], sep = ";", dec = ".", header = TRUE, quote = "\"",
                         check.names = FALSE, colClasses = "character", na.strings = c("", "..", "-"), fill = TRUE)
  num <- function(p) { x <- suppressWarnings(as.numeric(d[[grep(p, names(d))[1]]])); x[is.na(x)] <- 0; x }
  out <- tibble::tibble(
    periodo = as.Date(paste0(substr(d[[1]], 1, 4), "-", substr(d[[1]], 5, 6), "-01")),
    pais    = trimws(sub("^\\d+\\.\\s*", "", d[[2]])),
    total   = num("^TOTAL SEXO TOTAL EDAD$"), mujeres = num("^Mujer TOTAL EDAD$"), hombres = num("^Var.n TOTAL EDAD$"),
    menos35 = num("^TOTAL SEXO Menos de 35"), de35a54 = num("^TOTAL SEXO Entre 35 y 54"), mas54 = num("^TOTAL SEXO M.s de 54"))
  out <- out[!is.na(out$periodo), ]
  tot <- out[toupper(out$pais) == "TOTAL", ]; esp <- out[out$pais == "España", ]
  if (!nrow(tot) || !nrow(esp)) stop("faltan las filas TOTAL o España")
  esp <- esp[match(tot$periodo, esp$periodo), ]
  ext <- tot; ext$pais <- "Total personas extranjeras"
  for (c in c("total", "mujeres", "hombres", "menos35", "de35a54", "mas54")) ext[[c]] <- tot[[c]] - esp[[c]]
  out$pais[out$pais == "NO CONSTA"] <- "No consta"
  dplyr::bind_rows(ext, out[toupper(out$pais) != "TOTAL", ])
}
cargar_ext_paises <- function(forzar = TRUE) {
  dir <- file.path("data_raw", "pxweb"); dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  message("· Seguridad Social (PXWeb): extranjeros por país")
  x <- con_cache(url_ss_pxweb_paises, dir, "pxweb_ext_paises", ".csv", forzar = forzar, procesar = procesar_pxweb_paises)
  if (is.null(x)) {
    aviso <- "No se ha podido leer la tabla de afiliación extranjera por país (PXWeb)"
    message("⚠ ", aviso); if (nzchar(Sys.getenv("GITHUB_ACTIONS"))) cat("::warning::", aviso, "\n", sep = "")
  }
  x
}

#' Descarga las tablas (siempre: cada consulta trae la serie entera) y las
#' procesa. Si una descarga falla, se usa la última versión guardada en caché.
cargar_ss_pxweb <- function(forzar = TRUE) {
  dir <- file.path("data_raw", "pxweb"); dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  procesos <- list(edad = procesar_pxweb_edad, jornada = procesar_pxweb_jornada, sea = procesar_pxweb_sea,
                   regimen = procesar_pxweb_regimen, seccion09 = procesar_pxweb_seccion, seccion25 = procesar_pxweb_seccion,
                   ext = procesar_pxweb_ext, ext_sec09 = procesar_pxweb_ext_seccion, ext_sec25 = procesar_pxweb_ext_seccion)
  todo <- dplyr::bind_rows(lapply(names(urls_ss_pxweb), function(k) {
    message("· Seguridad Social (PXWeb): ", k)
    x <- con_cache(urls_ss_pxweb[[k]], dir, paste0("pxweb_", k), ".csv", forzar = forzar, procesar = procesos[[k]])
    if (is.null(x)) {
      aviso <- paste0("No se ha podido leer la tabla «", k, "» de la Seguridad Social (PXWeb)")
      message("⚠ ", aviso); if (nzchar(Sys.getenv("GITHUB_ACTIONS"))) cat("::warning::", aviso, "\n", sep = "")
    }
    x
  }))
  # Secciones: cada consulta trae solo su CNAE (la de 2009 acaba en dic-25, la de 2025 empieza en ene-26)
  if (!"seccion" %in% names(todo)) todo$seccion <- NA_character_
  if (!"regimen" %in% names(todo)) todo$regimen <- NA_character_
  # Gran sector: secciones del R. General sin S.E. y Autónomos + S.E. Agrario (agricultura) y Hogar (servicios)
  sectores <- todo |>
    dplyr::filter(indicador == "sec_total") |>
    dplyr::mutate(sector = sector_desde_seccion(seccion)) |>
    dplyr::filter(!is.na(sector)) |>
    dplyr::group_by(periodo, cod_prov, sector) |>
    dplyr::summarise(valor = sum(valor, na.rm = TRUE), .groups = "drop") |>
    dplyr::transmute(periodo, cod_prov, indicador = paste0("afil_sector_", sector), valor)
  dplyr::bind_rows(todo, sectores)
}
