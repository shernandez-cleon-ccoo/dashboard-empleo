# ══════════════════════════════════════════════════════════════════════
#  TABLA MAESTRA DE TERRITORIOS Y UTILIDADES COMUNES
#  Todo se cruza por código INE de provincia, así SS y SEPE casan
#  aunque escriban los nombres de forma distinta.
# ══════════════════════════════════════════════════════════════════════

provincias <- tibble::tribble(
  ~cod_prov, ~provincia,               ~cod_ccaa, ~ccaa,
   4L, "Almería",                 "01", "Andalucía",
  11L, "Cádiz",                   "01", "Andalucía",
  14L, "Córdoba",                 "01", "Andalucía",
  18L, "Granada",                 "01", "Andalucía",
  21L, "Huelva",                  "01", "Andalucía",
  23L, "Jaén",                    "01", "Andalucía",
  29L, "Málaga",                  "01", "Andalucía",
  41L, "Sevilla",                 "01", "Andalucía",
  22L, "Huesca",                  "02", "Aragón",
  44L, "Teruel",                  "02", "Aragón",
  50L, "Zaragoza",                "02", "Aragón",
  33L, "Asturias",                "03", "Asturias",
   7L, "Illes Balears",           "04", "Illes Balears",
  35L, "Las Palmas",              "05", "Canarias",
  38L, "Santa Cruz de Tenerife",  "05", "Canarias",
  39L, "Cantabria",               "06", "Cantabria",
   5L, "Ávila",                   "07", "Castilla y León",
   9L, "Burgos",                  "07", "Castilla y León",
  24L, "León",                    "07", "Castilla y León",
  34L, "Palencia",                "07", "Castilla y León",
  37L, "Salamanca",               "07", "Castilla y León",
  40L, "Segovia",                 "07", "Castilla y León",
  42L, "Soria",                   "07", "Castilla y León",
  47L, "Valladolid",              "07", "Castilla y León",
  49L, "Zamora",                  "07", "Castilla y León",
   2L, "Albacete",                "08", "Castilla-La Mancha",
  13L, "Ciudad Real",             "08", "Castilla-La Mancha",
  16L, "Cuenca",                  "08", "Castilla-La Mancha",
  19L, "Guadalajara",             "08", "Castilla-La Mancha",
  45L, "Toledo",                  "08", "Castilla-La Mancha",
   8L, "Barcelona",               "09", "Cataluña",
  17L, "Girona",                  "09", "Cataluña",
  25L, "Lleida",                  "09", "Cataluña",
  43L, "Tarragona",               "09", "Cataluña",
   3L, "Alicante/Alacant",        "10", "Comunitat Valenciana",
  12L, "Castellón/Castelló",      "10", "Comunitat Valenciana",
  46L, "Valencia/València",       "10", "Comunitat Valenciana",
   6L, "Badajoz",                 "11", "Extremadura",
  10L, "Cáceres",                 "11", "Extremadura",
  15L, "A Coruña",                "12", "Galicia",
  27L, "Lugo",                    "12", "Galicia",
  32L, "Ourense",                 "12", "Galicia",
  36L, "Pontevedra",              "12", "Galicia",
  28L, "Madrid",                  "13", "Comunidad de Madrid",
  30L, "Murcia",                  "14", "Región de Murcia",
  31L, "Navarra",                 "15", "Comunidad Foral de Navarra",
   1L, "Araba/Álava",             "16", "País Vasco",
  48L, "Bizkaia",                 "16", "País Vasco",
  20L, "Gipuzkoa",                "16", "País Vasco",
  26L, "La Rioja",                "17", "La Rioja",
  51L, "Ceuta",                   "18", "Ceuta",
  52L, "Melilla",                 "19", "Melilla"
)

# ── Normalización de texto ──────────────────────────────────────────
norm_txt <- function(x) {
  x <- stringi::stri_trans_general(as.character(x), "Latin-ASCII")
  gsub("[^A-Z0-9]", "", toupper(x))
}

# Variantes de nombre que usan TGSS y SEPE (además del nombre oficial)
alias_provincias <- list(
  "1"  = c("ARABA/ALAVA", "ALAVA", "ARABA", "ALAVA/ARABA"),
  "3"  = c("ALICANTE", "ALACANT", "ALICANTE/ALACANT"),
  "7"  = c("ILLES BALEARS", "BALEARS ILLES", "BALEARS (ILLES)", "BALEARS, ILLES",
           "ISLAS BALEARES", "BALEARES", "BALEARS"),
  "12" = c("CASTELLON", "CASTELLO", "CASTELLON/CASTELLO", "CASTELLO/CASTELLON"),
  "15" = c("CORUNA A", "CORUÑA, A", "A CORUÑA", "LA CORUÑA", "CORUÑA"),
  "17" = c("GERONA"),
  "20" = c("GUIPUZCOA"),
  "25" = c("LERIDA"),
  "26" = c("RIOJA LA", "RIOJA, LA", "RIOJA"),
  "28" = c("COM. DE MADRID", "COMUNIDAD DE MADRID", "MADRID, COMUNIDAD DE", "C. DE MADRID"),
  "30" = c("REGION DE MURCIA", "MURCIA, REGION DE", "REG. DE MURCIA"),
  "31" = c("COM. FORAL DE NAVARRA", "COMUNIDAD FORAL DE NAVARRA",
           "NAVARRA, COMUNIDAD FORAL DE", "COM. F. DE NAVARRA"),
  "32" = c("ORENSE"),
  "33" = c("PRINCIPADO DE ASTURIAS", "ASTURIAS, PRINCIPADO DE", "P. DE ASTURIAS"),
  "35" = c("PALMAS LAS", "PALMAS, LAS"),
  "38" = c("STA. CRUZ DE TENERIFE", "S.C. TENERIFE", "S. C. TENERIFE",
           "S.C. DE TENERIFE", "SANTA CRUZ TENERIFE"),
  "46" = c("VALENCIA", "VALENCIA/VALENCIA"),
  "48" = c("VIZCAYA")
)

diccionario_provincias <- dplyr::bind_rows(
  tibble::tibble(clave = norm_txt(provincias$provincia), cod_prov = provincias$cod_prov),
  purrr::imap_dfr(alias_provincias, ~ tibble::tibble(clave = norm_txt(.x), cod_prov = as.integer(.y)))
) |>
  dplyr::distinct(clave, .keep_all = TRUE)

#' Devuelve el código INE de provincia a partir de un código o un nombre.
#' Lo que no es provincia (totales, CCAA pluriprovinciales…) devuelve NA.
cod_prov_desde <- function(x) {
  txt <- trimws(as.character(x))
  num <- suppressWarnings(as.integer(sub("\\.0+$", "", txt)))
  num[!is.na(num) & !(num %in% 1:52)] <- NA_integer_
  sin_num <- is.na(num) & !is.na(txt)
  num[sin_num] <- diccionario_provincias$cod_prov[match(norm_txt(txt[sin_num]),
                                                         diccionario_provincias$clave)]
  num
}

# Nombres de comunidad tal como los escriben SEPE y TGSS → id "CAxx"
alias_ccaa <- list(
  "01" = c("ANDALUCIA"), "02" = c("ARAGON"),
  "03" = c("PRINCIPADO DE ASTURIAS", "ASTURIAS", "ASTURIAS, PRINCIPADO DE", "P. DE ASTURIAS"),
  "04" = c("ILLES BALEARS", "BALEARS, ILLES", "BALEARES"), "05" = c("CANARIAS"), "06" = c("CANTABRIA"),
  "07" = c("CASTILLA Y LEON"), "08" = c("CASTILLA-LA MANCHA", "CASTILLA - LA MANCHA", "CASTILLA LA MANCHA"),
  "09" = c("CATALUÑA", "CATALUNYA"),
  "10" = c("COM. VALENCIANA", "COMUNITAT VALENCIANA", "COMUNIDAD VALENCIANA", "COM.VALENCIANA"),
  "11" = c("EXTREMADURA"), "12" = c("GALICIA"),
  "13" = c("COM. DE MADRID", "COMUNIDAD DE MADRID", "MADRID", "COM.DE MADRID", "MADRID, COMUNIDAD DE"),
  "14" = c("REGION DE MURCIA", "MURCIA", "REG. DE MURCIA", "MURCIA, REGION DE"),
  "15" = c("COM. FORAL DE NAVARRA", "NAVARRA", "COMUNIDAD FORAL DE NAVARRA", "COM. F. DE NAVARRA"),
  "16" = c("PAIS VASCO", "EUSKADI"), "17" = c("LA RIOJA", "RIOJA, LA", "RIOJA LA"),
  "18" = c("CEUTA"), "19" = c("MELILLA")
)
diccionario_ccaa <- purrr::imap_dfr(alias_ccaa, ~ tibble::tibble(clave = norm_txt(.x), id = paste0("CA", .y)))

#' Id de comunidad ("CA07") a partir del nombre; NA si no es una comunidad
id_ccaa_desde <- function(x) diccionario_ccaa$id[match(norm_txt(x), diccionario_ccaa$clave)]

# ── Territorios analizables: España, CCAA y provincias ──────────────
territorios <- dplyr::bind_rows(
  tibble::tibble(id = "ES", nombre = "España", nivel = "España", padre = NA_character_, orden = 0),
  provincias |>
    dplyr::distinct(cod_ccaa, ccaa) |>
    dplyr::transmute(id = paste0("CA", cod_ccaa), nombre = ccaa, nivel = "Comunidad autónoma",
                     padre = "ES", orden = as.numeric(cod_ccaa)),
  provincias |>
    dplyr::transmute(id = sprintf("PR%02d", cod_prov), nombre = provincia, nivel = "Provincia",
                     padre = paste0("CA", cod_ccaa), orden = 100 + cod_prov)
)

# Relación provincia → territorios que la contienen (para agregar)
pertenencia <- dplyr::bind_rows(
  provincias |> dplyr::transmute(cod_prov, id = "ES"),
  provincias |> dplyr::transmute(cod_prov, id = paste0("CA", cod_ccaa)),
  provincias |> dplyr::transmute(cod_prov, id = sprintf("PR%02d", cod_prov))
)

# ── Periodos y números ──────────────────────────────────────────────
#' Convierte cualquier formato de periodo (Date, 202406, "2024-06",
#' "06-2024", "06_2024", serial Excel) al día 1 del mes.
normalizar_periodo <- function(x) {
  if (inherits(x, c("Date", "POSIXt"))) return(lubridate::floor_date(as.Date(x), "month"))
  x <- gsub("_", "-", trimws(as.character(x)))
  out <- rep(as.Date(NA), length(x))
  aplicar <- function(patron, f) {
    m <- !is.na(x) & grepl(patron, x)
    if (any(m)) out[m] <<- f(x[m])
  }
  aplicar("^\\d{6}(\\.0+)?$", function(v) as.Date(paste0(substr(v, 1, 4), "-", substr(v, 5, 6), "-01")))
  aplicar("^\\d{4}-\\d{1,2}$", function(v) as.Date(paste0(v, "-01")))
  aplicar("^\\d{1,2}-\\d{4}$", function(v) {
    p <- strsplit(v, "-")
    as.Date(sprintf("%s-%02d-01", vapply(p, `[`, "", 2), as.integer(vapply(p, `[`, "", 1))))
  })
  aplicar("^\\d{4}-\\d{2}-\\d{2}", function(v) lubridate::floor_date(as.Date(substr(v, 1, 10)), "month"))
  aplicar("^\\d{5}(\\.0+)?$", function(v) lubridate::floor_date(as.Date(as.numeric(v), origin = "1899-12-30"), "month"))
  out
}

#' Convierte a número aceptando "1.234", "1.234,5", "1234.5", " - "…
parse_num <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  x <- gsub("[^0-9,.-]", "", as.character(x))
  miles <- grepl("^-?\\d{1,3}(\\.\\d{3})+$", x)
  x[miles] <- gsub(".", "", x[miles], fixed = TRUE)
  coma <- grepl(",", x)
  x[coma] <- sub(",", ".", gsub(".", "", x[coma], fixed = TRUE), fixed = TRUE)
  suppressWarnings(as.numeric(x))
}

limpiar_nombres <- function(df) {
  if (requireNamespace("janitor", quietly = TRUE)) return(janitor::clean_names(df))
  n <- tolower(stringi::stri_trans_general(names(df), "Latin-ASCII"))
  n <- gsub("^_|_$", "", gsub("_+", "_", gsub("[^a-z0-9]", "_", n)))
  names(df) <- make.unique(n, sep = "_")
  df
}

#' Descarga con caché. Comprueba que lo descargado es realmente un Excel
#' (algunos servidores devuelven una página HTML con código 200).
descargar <- function(url, destino, forzar = FALSE, verificar_ssl = TRUE) {
  if (file.exists(destino) && file.size(destino) > 0 && !forzar) return(TRUE)
  cfg <- if (verificar_ssl) httr::config() else httr::config(ssl_verifypeer = FALSE)
  r <- tryCatch(httr::GET(url, httr::user_agent("Mozilla/5.0"), cfg, httr::timeout(180)),
                error = function(e) e)
  if (inherits(r, "error") || httr::status_code(r) != 200) {
    message("   ✖ No se pudo descargar: ", basename(destino),
            if (!inherits(r, "error")) paste0(" (HTTP ", httr::status_code(r), ")"))
    return(file.exists(destino))
  }
  bytes <- httr::content(r, "raw")
  es_excel <- length(bytes) > 4 &&
    (identical(bytes[1:4], as.raw(c(0xD0, 0xCF, 0x11, 0xE0))) ||   # .xls
     identical(bytes[1:2], as.raw(c(0x50, 0x4B))))                   # .xlsx (zip)
  es_csv <- endsWith(destino, ".csv") && length(bytes) > 1 && bytes[1] == as.raw(0x22)   # CSV de PXWeb: empieza por comillas
  if (!es_excel && !es_csv) {
    message("   ✖ La respuesta no es un Excel", if (endsWith(destino, ".csv")) " ni un CSV", ": ", basename(destino))
    return(file.exists(destino))
  }
  writeBin(bytes, destino)
  TRUE
}

#' Si un mismo dato aparece dos veces para una provincia (p. ej. la fila de
#' la CCAA uniprovincial y la de la provincia), se queda con la primera.
quitar_duplicados <- function(df, ...) {
  n0 <- nrow(df)
  df <- dplyr::distinct(df, ..., .keep_all = TRUE)
  if (nrow(df) < n0) message("   · Eliminadas ", n0 - nrow(df), " filas duplicadas")
  df
}
