# ══════════════════════════════════════════════════════════════════════
#  RESPALDO: FICHEROS EXCEL MENSUALES DE LA SEGURIDAD SOCIAL
#  Si las consultas de PXWeb aún no tienen el último mes (pueden publicarse
#  algo más tarde que los Excel), ese mes se toma del Excel del año en curso.
#  El enlace del Excel no se escribe a mano: se busca en la página de la
#  Seguridad Social donde se publica, así que tampoco cambia nada al empezar el año.
#  Cuando PXWeb se pone al día, el panel se rehace entero desde PXWeb.
# ══════════════════════════════════════════════════════════════════════

#' Enlace del Excel del año `anio` en la página de la Seguridad Social.
#' tipo = "afiliacion" (afiliación media) o "extranjeros" (afiliación media de extranjeros)
enlace_ss_excel <- function(tipo, anio) {
  pagina <- paginas_ss_excel[[tipo]]
  r <- tryCatch(httr::GET(pagina, httr::user_agent("Mozilla/5.0"), httr::timeout(60)), error = function(e) NULL)
  if (is.null(r) || httr::status_code(r) != 200) return(NULL)
  html <- httr::content(r, "text", encoding = "UTF-8")
  hrefs <- regmatches(html, gregexpr('href="[^"]+\\.xlsx?[^"]*"', html))[[1]]
  hrefs <- gsub("&amp;", "&", sub('^href="', "", sub('"$', "", hrefs)))
  txt <- utils::URLdecode(hrefs)
  patron <- if (tipo == "afiliacion") paste0("/Afiliaci\u00f3n\\+", anio, "[^/]*\\.xlsx") else
    paste0("Medios\\+?Extranjeros\\+?", anio, "[^/]*\\.xlsx")
  ok <- grepl(patron, txt, perl = TRUE) & !grepl("UD|ltimo|Serie", txt)
  if (!any(ok)) return(NULL)
  u <- hrefs[which(ok)[1]]
  if (startsWith(u, "/")) u <- paste0("https://www.seg-social.es", u)
  sub("&CONVERT_TO.*$", "", u)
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


#' Filas del Excel del año en curso posteriores al último mes que ya trae PXWeb.
#' Devuelve NULL si PXWeb está al día o si el Excel tampoco tiene el mes.
respaldo_excel_ss <- function(ss_px, mes_obj) {
  ultimo <- function(inds) { x <- ss_px$periodo[ss_px$indicador %in% inds]; if (length(x)) max(x) else as.Date("1900-01-01") }
  out <- list()
  casos <- list(afiliacion = list(inds = "afiliacion", proc = procesar_afiliacion),
                extranjeros = list(inds = "afil_extranjera", proc = procesar_extranjeros))
  for (tipo in names(casos)) {
    desde <- ultimo(casos[[tipo]]$inds)
    if (desde >= mes_obj) next
    anio <- format(mes_obj, "%Y")
    message("· PXWeb aún no tiene ", if (tipo == "afiliacion") "la afiliación" else "la afiliación extranjera",
            " de ", format(mes_obj, "%m/%Y"), ": se busca en el Excel de la Seguridad Social")
    url <- enlace_ss_excel(tipo, anio)
    if (is.null(url)) { message("   ✖ No encuentro el Excel de ", anio, " en la web de la Seguridad Social"); next }
    tmp <- file.path(tempdir(), paste0("ss_", tipo, "_", anio, ".xlsx"))
    if (!descargar(url, tmp, forzar = TRUE)) next
    x <- tryCatch(casos[[tipo]]$proc(tmp, hojas_ss_excel), error = function(e) { message("   ✖ ", conditionMessage(e)); NULL })
    if (is.null(x) || !nrow(x)) next
    x <- x[x$periodo > desde, ]
    if (nrow(x)) {
      message("   ✔ Excel: ", paste(format(sort(unique(x$periodo)), "%m/%Y"), collapse = ", "))
      out[[tipo]] <- x
    }
  }
  if (length(out)) dplyr::bind_rows(out)
}
