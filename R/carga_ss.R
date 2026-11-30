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
con_cache <- function(url, dir_cache, nombre, ext, forzar, procesar, verificar_ssl = TRUE) {
  rds <- file.path(dir_cache, paste0(nombre, ".rds"))
  if (file.exists(rds) && !forzar) return(readRDS(rds))
  excel <- file.path(dir_cache, paste0(nombre, ext))
  if (!descargar(url, excel, forzar = TRUE, verificar_ssl = verificar_ssl)) {
    return(if (file.exists(rds)) readRDS(rds) else NULL)
  }
  out <- tryCatch(procesar(excel), error = function(e) {
    message("   ✖ ", basename(excel), ": ", conditionMessage(e)); NULL
  })
  if (is.null(out) || !nrow(out)) return(if (file.exists(rds)) readRDS(rds) else NULL)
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

procesar_afiliacion <- function(path, hojas) {
  out <- list()
  reg <- leer_hoja_ss(path, hojas$regimen)
  if (!is.null(reg)) {
    out$afil <- reg |>
      dplyr::group_by(periodo, cod_prov) |>
      dplyr::summarise(valor = sum(saldos, na.rm = TRUE), .groups = "drop") |>
      dplyr::mutate(indicador = "afiliacion")
  }
  act <- leer_hoja_ss(path, hojas$actividad)
  if (!is.null(act)) {
    col_sec <- grep("seccion", names(act), value = TRUE)[1]
    if (is.na(col_sec)) {
      warning("No encuentro la columna de sección CNAE en ", hojas$actividad)
    } else {
      out$act <- act |>
        dplyr::mutate(sector = sector_desde_seccion(.data[[col_sec]])) |>
        dplyr::filter(!is.na(sector)) |>
        dplyr::group_by(periodo, cod_prov, sector) |>
        dplyr::summarise(valor = sum(saldos, na.rm = TRUE), .groups = "drop") |>
        dplyr::mutate(indicador = paste0("afil_rg_", sector)) |>
        dplyr::select(-sector)
    }
  }
  dplyr::bind_rows(out)
}

procesar_extranjeros <- function(path, hojas) {
  ext <- leer_hoja_ss(path, hojas$ext_sexo)
  if (is.null(ext)) return(NULL)
  ext |>
    dplyr::group_by(periodo, cod_prov) |>
    dplyr::summarise(valor = sum(saldos, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(indicador = "afil_extranjera")
}

#' Afiliación media total, por gran sector (Régimen General) y extranjera
cargar_ss_afiliacion <- function(dir_cache = "data_raw", forzar = character()) {
  dir.create(dir_cache, showWarnings = FALSE, recursive = TRUE)
  salida <- list()
  for (anio in names(urls_ss_afiliacion)) {
    message("▶ Seguridad Social · afiliación ", anio)
    salida[[paste0("afil_", anio)]] <- con_cache(
      urls_ss_afiliacion[[anio]], dir_cache, paste0("ss_afiliacion_", anio), ".xlsx",
      forzar = anio %in% forzar, procesar = function(p) procesar_afiliacion(p, hojas_ss[[anio]]))
  }
  for (anio in names(urls_ss_extranjeros)) {
    message("▶ Seguridad Social · afiliación extranjera ", anio)
    salida[[paste0("ext_", anio)]] <- con_cache(
      urls_ss_extranjeros[[anio]], dir_cache, paste0("ss_extranjeros_", anio), ".xlsx",
      forzar = anio %in% forzar, procesar = function(p) procesar_extranjeros(p, hojas_ss[[anio]]))
  }
  # Si un mes aparece en dos ficheros anuales, manda el más reciente
  dplyr::bind_rows(rev(salida)) |>
    quitar_duplicados(periodo, cod_prov, indicador)
}

#' Altas y bajas por régimen. Lee los dos bloques fijos de cada pestaña
#' "MM-AAAA" igual que tu app: A7:L68 (General, Agrario, Hogar) y
#' A79:L140 (Autónomos, Mar, Carbón).
parsear_altas_bajas <- function(path) {
  hojas <- readxl::excel_sheets(path)
  hojas <- hojas[grepl("^\\d{2}[-_]\\d{4}$", hojas)]

  leer_bloque <- function(hoja, rango, regimenes) {
    d <- suppressMessages(readxl::read_excel(path, sheet = hoja, range = rango, col_names = FALSE,
                                             col_types = "text", .name_repair = "minimal"))
    d <- as.data.frame(d)
    if (ncol(d) < 12) d[, (ncol(d) + 1):12] <- NA
    names(d) <- paste0("c", seq_len(ncol(d)))
    cod <- cod_prov_desde(d$c1)
    posiciones <- list(c(3, 4), c(7, 8), c(11, 12))
    purrr::map2_dfr(regimenes, posiciones, function(reg, pos) {
      tibble::tibble(cod_prov = cod,
                     regimen  = reg,
                     altas    = parse_num(d[[pos[1]]]),
                     bajas    = parse_num(d[[pos[2]]]))
    })
  }

  purrr::map_dfr(hojas, function(h) {
    dplyr::bind_rows(
      leer_bloque(h, "A7:L68",   c("general", "agrario", "hogar")),
      leer_bloque(h, "A79:L140", c("autonomos", "mar", "carbon"))
    ) |>
      dplyr::filter(!is.na(cod_prov)) |>
      dplyr::mutate(periodo = normalizar_periodo(h))
  })
}

cargar_ss_altas_bajas <- function(dir_cache = "data_raw", forzar = character()) {
  dir.create(dir_cache, showWarnings = FALSE, recursive = TRUE)
  res <- purrr::imap(urls_ss_altas_bajas, function(url, anio) {
    message("▶ Seguridad Social · altas y bajas ", anio)
    con_cache(url, dir_cache, paste0("ss_altas_bajas_", anio), ".xls",
              forzar = anio %in% forzar, procesar = parsear_altas_bajas)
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
