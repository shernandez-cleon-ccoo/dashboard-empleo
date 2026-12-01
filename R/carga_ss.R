# ══════════════════════════════════════════════════════════════════════
#  CARGA DE DATOS DE LA SEGURIDAD SOCIAL (TGSS)
#  Salida: tibble largo  periodo | cod_prov | indicador | valor
#
#  Caché: cada fichero anual ya procesado se guarda como .rds pequeño en
#  data_raw/. Los años cerrados no se vuelven a descargar; el año en curso
#  se descarga de nuevo cuando se fuerza (porque la TGSS lo amplía cada mes).
#  El Excel original se borra tras procesarlo, para que la caché ocupe poco
#  y pueda subirse a GitHub.
# ══════════════════════════════════════════════════════════════════════

# Sección CNAE → gran sector. Vale para CNAE-2009 y CNAE-2025: aunque en
# la CNAE-2025 las letras de los servicios se desplazan (J se divide en
# J y K, etc.), A, B-E y F no cambian y todo lo demás son servicios.
sector_desde_seccion <- function(s) {
  s <- toupper(substr(trimws(as.character(s)), 1, 1))
  dplyr::case_when(
    s == "A"                     ~ "agricultura",
    s %in% c("B", "C", "D", "E") ~ "industria",
    s == "F"                     ~ "construccion",
    s %in% LETTERS[7:22]         ~ "servicios",
    TRUE                         ~ NA_character_
  )
}

#' Devuelve el .rds en caché o, si no existe (o se fuerza), descarga el
#' Excel, lo procesa con `procesar(ruta_excel)`, guarda el .rds y borra el Excel.
#' Pestañas de un año; si el año aún no está en config_fuentes.R, las del último
#' año configurado (la TGSS no suele cambiarlas de un año a otro)
hojas_del_anio <- function(anio) hojas_ss[[anio]] %||% hojas_ss[[max(names(hojas_ss))]]
if (!exists("%||%")) `%||%` <- function(a, b) if (is.null(a)) b else a

con_cache <- function(url, dir_cache, nombre, ext, forzar, procesar, verificar_ssl = TRUE) {
  rds <- file.path(dir_cache, paste0(nombre, "_", version_cache, ".rds"))
  if (file.exists(rds) && !forzar) return(readRDS(rds))
  excel <- file.path(dir_cache, paste0(nombre, ext))
  if (!descargar(url, excel, forzar = TRUE, verificar_ssl = verificar_ssl)) {
    return(if (file.exists(rds)) readRDS(rds) else NULL)
  }
  out <- tryCatch(procesar(excel), error = function(e) {
    message("   ✖ ", basename(excel), ": ", conditionMessage(e)); NULL
  })
  if (is.null(out) || !nrow(out)) {
    message("   ✖ ", basename(excel), ": se ha descargado pero no se ha podido leer ningún dato ",
            "(¿cambió la estructura o el nombre de las pestañas?)")
    return(if (file.exists(rds)) readRDS(rds) else NULL)
  }
  saveRDS(out, rds)
  unlink(excel)
  out
}

leer_hoja_ss <- function(path, hoja) {
  if (!hoja %in% readxl::excel_sheets(path)) {
    warning("No existe la hoja '", hoja, "' en ", basename(path))
    return(NULL)
  }
  df <- suppressMessages(readxl::read_excel(path, sheet = hoja)) |> limpiar_nombres()
  faltan <- setdiff(c("periodo", "provincia", "saldos"), names(df))
  if (length(faltan)) {
    warning("En '", hoja, "' (", basename(path), ") faltan columnas: ", paste(faltan, collapse = ", "))
    return(NULL)
  }
  df |>
    dplyr::mutate(periodo  = normalizar_periodo(periodo),
                  cod_prov = cod_prov_desde(provincia),
                  saldos   = parse_num(saldos)) |>
    dplyr::filter(!is.na(periodo), !is.na(cod_prov))
}

# Afiliación a los sistemas especiales agrario y de hogar por provincia: no
# aparecen en las hojas por sección, así que se suman a A y a U (hogares).
sistemas_especiales <- function(df, col_reg) {
  df |>
    dplyr::mutate(des = toupper(.data[[col_reg]]),
                  seccion = dplyr::case_when(grepl("AGRARIO", des) ~ "A", grepl("HOGAR", des) & periodo >= cambio_cnae ~ "U", grepl("HOGAR", des) ~ "T")) |>
    dplyr::filter(!is.na(seccion)) |>
    dplyr::group_by(periodo, cod_prov, seccion) |>
    dplyr::summarise(valor = sum(saldos, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(regimen = "se")   # sistemas especiales agrario y de hogar (dentro del R. General)
}

# Filas por sección: se marcan con indicador "sec_total" o "sec_ext" y
# columnas seccion / regimen; construir_panel() las separa del resto.
filas_seccion <- function(act, col_reg, extra = NULL, indicador) {
  col_sec <- grep("seccion", names(act), value = TRUE)[1]
  if (is.na(col_sec) || is.na(col_reg)) return(NULL)
  act |>
    dplyr::mutate(seccion = normalizar_seccion(.data[[col_sec]], periodo),
                  regimen = regimen_seccion(.data[[col_reg]])) |>
    dplyr::filter(!is.na(seccion), !is.na(regimen)) |>
    dplyr::select(periodo, cod_prov, seccion, regimen, valor = saldos) |>
    dplyr::bind_rows(extra) |>
    dplyr::group_by(periodo, cod_prov, seccion, regimen) |>
    dplyr::summarise(valor = sum(valor, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(indicador = indicador)
}

procesar_afiliacion <- function(path, hojas) {
  out <- list()
  se <- NULL
  reg <- leer_hoja_ss(path, hojas$regimen)
  if (!is.null(reg)) {
    out$afil <- reg |>
      dplyr::group_by(periodo, cod_prov) |>
      dplyr::summarise(valor = sum(saldos, na.rm = TRUE), .groups = "drop") |>
      dplyr::mutate(indicador = "afiliacion")

    # Régimen: General (con S.E. Agrario y Hogar), Autónomos (SETA y no SETA), Mar y Carbón
    col_reg <- grep("^des_?reg", names(reg), value = TRUE)[1]
    if (!is.na(col_reg)) {
      out$reg <- reg |>
        dplyr::mutate(des = toupper(.data[[col_reg]]),
                      indicador = dplyr::case_when(grepl("AUTONOMOS", des) ~ "afil_autonomos",
                                                   grepl("MAR|CARBON", des)  ~ "afil_mar_carbon",
                                                   TRUE                      ~ "afil_general")) |>
        dplyr::group_by(periodo, cod_prov, indicador) |>
        dplyr::summarise(valor = sum(saldos, na.rm = TRUE), .groups = "drop")
      se <- sistemas_especiales(reg, col_reg)
    }
    col_sexo <- grep("sexo", names(reg), value = TRUE)[1]
    if (!is.na(col_sexo)) {
      out$sexo <- reg |>
        dplyr::mutate(s = toupper(substr(trimws(.data[[col_sexo]]), 1, 1)),
                      indicador = dplyr::case_when(s == "M" ~ "afil_mujeres", s %in% c("V", "H") ~ "afil_hombres")) |>
        dplyr::filter(!is.na(indicador)) |>
        dplyr::group_by(periodo, cod_prov, indicador) |>
        dplyr::summarise(valor = sum(saldos, na.rm = TRUE), .groups = "drop")
    }
  }

  # Hoja por sección: Régimen General (sin sistemas especiales) y Autónomos
  act <- leer_hoja_ss(path, hojas$actividad)
  if (!is.null(act)) {
    col_sec <- grep("seccion", names(act), value = TRUE)[1]
    col_reg_act <- grep("^des_?reg", names(act), value = TRUE)[1]
    if (is.na(col_sec)) {
      warning("No encuentro la columna de sección CNAE en ", hojas$actividad)
    } else {
      # Gran sector (con S.E. Agrario en agricultura y S.E. Hogar en servicios)
      out$act <- act |>
        dplyr::mutate(sector = sector_desde_seccion(.data[[col_sec]])) |>
        dplyr::filter(!is.na(sector)) |>
        dplyr::select(periodo, cod_prov, sector, valor = saldos) |>
        dplyr::bind_rows(if (!is.null(se)) dplyr::transmute(se, periodo, cod_prov, valor,
                                                             sector = ifelse(seccion == "A", "agricultura", "servicios"))) |>
        dplyr::group_by(periodo, cod_prov, sector) |>
        dplyr::summarise(valor = sum(valor, na.rm = TRUE), .groups = "drop") |>
        dplyr::mutate(indicador = paste0("afil_sector_", sector)) |>
        dplyr::select(-sector)
      # Detalle por sección armonizada (denominador del peso extranjero)
      out$sec <- filas_seccion(act, col_reg_act, se, "sec_total")
    }
  }
  # Régimen General sin sistemas especiales, por tipo de contrato (tabla 9)
  if (!is.null(hojas$contrato)) {
    ctr <- leer_hoja_ss(path, hojas$contrato)
    if (!is.null(ctr) && "contrato" %in% names(ctr)) {
      out$ctr <- ctr |>
        dplyr::mutate(c = toupper(contrato),
                      tipo = dplyr::case_when(grepl("FIJO|DISCONT", c)              ~ "afil_ctr_fijo_disc",
                                              grepl("^INDEFINIDO", c)               ~ "afil_ctr_indef_perm",
                                              grepl("^TEMPORAL|APREND|FORM|PRACT", c) ~ "afil_ctr_temporal",
                                              TRUE                                   ~ "afil_ctr_otros")) |>
        (\(x) dplyr::bind_rows(dplyr::mutate(x, indicador = tipo), dplyr::mutate(x, indicador = "afil_rg_sin_se")))() |>
        dplyr::group_by(periodo, cod_prov, indicador) |>
        dplyr::summarise(valor = sum(saldos, na.rm = TRUE), .groups = "drop")
    }
  }
  dplyr::bind_rows(out)
}

procesar_extranjeros <- function(path, hojas) {
  out <- list()
  se <- NULL
  ext <- leer_hoja_ss(path, hojas$ext_sexo)
  if (!is.null(ext)) {
    out$total <- ext |>
      dplyr::group_by(periodo, cod_prov) |>
      dplyr::summarise(valor = sum(saldos, na.rm = TRUE), .groups = "drop") |>
      dplyr::mutate(indicador = "afil_extranjera")
    col_cont <- grep("continente", names(ext), value = TRUE)[1]
    if (!is.na(col_cont)) {
      out$ue <- ext |>
        dplyr::mutate(c = toupper(.data[[col_cont]]),
                      indicador = dplyr::case_when(grepl("^NO UNION", c) ~ "afil_ext_no_ue",
                                                   grepl("UNION EUROPEA", c) ~ "afil_ext_ue")) |>
        dplyr::filter(!is.na(indicador)) |>
        dplyr::group_by(periodo, cod_prov, indicador) |>
        dplyr::summarise(valor = sum(saldos, na.rm = TRUE), .groups = "drop")
    }
    col_sexo <- grep("sexo", names(ext), value = TRUE)[1]
    if (!is.na(col_sexo)) {
      out$sexo <- ext |>
        dplyr::filter(toupper(substr(trimws(.data[[col_sexo]]), 1, 1)) == "M") |>
        dplyr::group_by(periodo, cod_prov) |>
        dplyr::summarise(valor = sum(saldos, na.rm = TRUE), .groups = "drop") |>
        dplyr::mutate(indicador = "afil_ext_mujeres")
    }
    col_reg <- grep("^des_?reg", names(ext), value = TRUE)[1]
    if (!is.na(col_reg)) se <- sistemas_especiales(ext, col_reg)
  }
  # Afiliación extranjera por sección (+ sistemas especiales)
  if (!is.null(hojas$ext_act)) {
    act <- leer_hoja_ss(path, hojas$ext_act)
    if (!is.null(act)) out$sec <- filas_seccion(act, grep("^des_?reg", names(act), value = TRUE)[1], se, "sec_ext")
  }
  dplyr::bind_rows(out)
}

#' Afiliación media total, por gran sector (Régimen General) y extranjera
cargar_ss_afiliacion <- function(dir_cache = "data_raw", forzar = character()) {
  dir.create(dir_cache, showWarnings = FALSE, recursive = TRUE)
  salida <- list()
  for (anio in names(urls_ss_afiliacion)) {
    message("▶ Seguridad Social · afiliación ", anio)
    salida[[paste0("afil_", anio)]] <- con_cache(
      urls_ss_afiliacion[[anio]], dir_cache, paste0("ss_afiliacion_", anio), ".xlsx",
      forzar = anio %in% forzar, procesar = function(p) procesar_afiliacion(p, hojas_del_anio(anio)))
  }
  for (anio in names(urls_ss_extranjeros)) {
    message("▶ Seguridad Social · afiliación extranjera ", anio)
    salida[[paste0("ext_", anio)]] <- con_cache(
      urls_ss_extranjeros[[anio]], dir_cache, paste0("ss_extranjeros_", anio), ".xlsx",
      forzar = anio %in% forzar, procesar = function(p) procesar_extranjeros(p, hojas_del_anio(anio)))
  }
  # Si un mes aparece en dos ficheros anuales, manda el más reciente
  todo <- dplyr::bind_rows(rev(salida))
  if (!"seccion" %in% names(todo)) todo$seccion <- NA_character_
  if (!"regimen" %in% names(todo)) todo$regimen <- NA_character_
  quitar_duplicados(todo, periodo, cod_prov, indicador, seccion, regimen)
}

#' Altas y bajas por régimen. Cada pestaña mensual tiene dos bloques:
#' General / Agrario / Hogar y Autónomos / Mar / Carbón. En vez de rangos
#' fijos, cada bloque se localiza por su cabecera "DIRECCIONES PROVINCIALES"
#' hasta la fila "T O T A L", porque el formato cambia entre años (desde
#' 2026 se intercalan filas "TOTAL <comunidad>"). Las pestañas se llaman
#' "MM-AAAA", "MM_AAAA" o con el nombre del mes ("Enero", en 2022-2023).
periodo_desde_hoja <- function(hoja, anio) {
  if (grepl("^\\d{2}[-_]\\d{4}$", hoja)) return(normalizar_periodo(hoja))
  mes <- match(norm_txt(hoja), norm_txt(meses_es_hojas))
  if (is.na(mes) || is.null(anio)) return(as.Date(NA))
  as.Date(sprintf("%s-%02d-01", anio, mes))
}
meses_es_hojas <- c("Enero", "Febrero", "Marzo", "Abril", "Mayo", "Junio", "Julio",
                    "Agosto", "Septiembre", "Octubre", "Noviembre", "Diciembre")

parsear_altas_bajas <- function(path, anio = NULL) {
  bloques_reg <- list(c("general", "agrario", "hogar"), c("autonomos", "mar", "carbon"))
  posiciones  <- list(c(3, 4), c(7, 8), c(11, 12))

  purrr::map_dfr(readxl::excel_sheets(path), function(h) {
    periodo <- periodo_desde_hoja(h, anio)
    if (is.na(periodo)) return(NULL)
    d <- suppressMessages(readxl::read_excel(path, sheet = h, range = "A1:L250", col_names = FALSE,
                                             col_types = "text", .name_repair = "minimal"))
    d <- as.data.frame(d)
    if (ncol(d) < 12) d[, (ncol(d) + 1):12] <- NA
    clave <- norm_txt(d[[1]])
    cabeceras <- which(clave == "DIRECCIONESPROVINCIALES")
    totales   <- which(clave == "TOTAL")
    if (length(cabeceras) < 2) {
      message("   ⚠ Hoja '", h, "': no encuentro los dos bloques de provincias")
      return(NULL)
    }
    purrr::map2_dfr(cabeceras[1:2], bloques_reg, function(ini, regs) {
      fin <- min(c(totales[totales > ini], nrow(d)))
      filas <- d[(ini + 1):fin, , drop = FALSE]
      cod <- cod_prov_desde(filas[[1]])
      purrr::map2_dfr(regs, posiciones, function(reg, pos) {
        tibble::tibble(cod_prov = cod, regimen = reg,
                       altas = parse_num(filas[[pos[1]]]),
                       bajas = parse_num(filas[[pos[2]]]))
      })
    }) |>
      dplyr::filter(!is.na(cod_prov)) |>
      dplyr::mutate(periodo = periodo)
  })
}

cargar_ss_altas_bajas <- function(dir_cache = "data_raw", forzar = character()) {
  dir.create(dir_cache, showWarnings = FALSE, recursive = TRUE)
  res <- purrr::imap(urls_ss_altas_bajas, function(url, anio) {
    message("▶ Seguridad Social · altas y bajas ", anio)
    con_cache(url, dir_cache, paste0("ss_altas_bajas_", anio), ".xls",
              forzar = anio %in% forzar, procesar = function(p) parsear_altas_bajas(p, anio))
  })
  res <- dplyr::bind_rows(rev(res))
  if (!nrow(res)) return(NULL)
  res |>
    quitar_duplicados(periodo, cod_prov, regimen) |>
    tidyr::pivot_longer(c(altas, bajas), names_to = "tipo", values_to = "valor") |>
    dplyr::mutate(indicador = paste0(tipo, "_", regimen),
                  valor = dplyr::coalesce(valor, 0)) |>
    dplyr::select(periodo, cod_prov, indicador, valor)
}
