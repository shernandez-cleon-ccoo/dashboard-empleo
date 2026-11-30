# ══════════════════════════════════════════════════════════════════════
#  SECCIONES DE ACTIVIDAD (CNAE-2009 hasta 2025, CNAE-2025 desde 2026)
#  Cada periodo se guarda en su propia clasificación. Nunca se comparan dos
#  periodos con clasificaciones distintas: esas variaciones quedan vacías.
# ══════════════════════════════════════════════════════════════════════

cambio_cnae <- as.Date("2026-01-01")
cnae_de <- function(periodo) ifelse(periodo >= cambio_cnae, "CNAE-2025", "CNAE-2009")

etiquetas_secciones <- dplyr::bind_rows(
  tibble::tribble(
    ~seccion, ~etiqueta_seccion,
    "A", "Agricultura, ganadería, silvicultura y pesca",
    "B", "Industrias extractivas",
    "C", "Industria manufacturera",
    "D", "Energía eléctrica, gas, vapor y aire acondicionado",
    "E", "Agua, saneamiento, residuos y descontaminación",
    "F", "Construcción",
    "G", "Comercio; reparación de vehículos",
    "H", "Transporte y almacenamiento",
    "I", "Hostelería",
    "J", "Información y comunicaciones",
    "K", "Actividades financieras y de seguros",
    "L", "Actividades inmobiliarias",
    "M", "Actividades profesionales, científicas y técnicas",
    "N", "Actividades administrativas y servicios auxiliares",
    "O", "Administración Pública y defensa",
    "P", "Educación",
    "Q", "Sanidad y servicios sociales",
    "R", "Actividades artísticas, recreativas y de entretenimiento",
    "S", "Otros servicios",
    "T", "Hogares como empleadores de personal doméstico",
    "U", "Organismos extraterritoriales") |> dplyr::mutate(cnae = "CNAE-2009"),
  tibble::tribble(
    ~seccion, ~etiqueta_seccion,
    "A", "Agricultura, ganadería, silvicultura y pesca",
    "B", "Industrias extractivas",
    "C", "Industria manufacturera",
    "D", "Energía eléctrica, gas, vapor y aire acondicionado",
    "E", "Agua, saneamiento, residuos y descontaminación",
    "F", "Construcción",
    "G", "Comercio",
    "H", "Transporte y almacenamiento",
    "I", "Hostelería",
    "J", "Edición, radiodifusión y producción de contenidos",
    "K", "Telecomunicaciones, programación e informática",
    "L", "Actividades financieras y de seguros",
    "M", "Actividades inmobiliarias",
    "N", "Actividades profesionales, científicas y técnicas",
    "O", "Actividades administrativas y servicios auxiliares",
    "P", "Administración Pública y defensa",
    "Q", "Educación",
    "R", "Sanidad y servicios sociales",
    "S", "Actividades artísticas, deportivas y recreativas",
    "T", "Otros servicios",
    "U", "Hogares como empleadores de personal doméstico",
    "V", "Organismos extraterritoriales") |> dplyr::mutate(cnae = "CNAE-2025")
)

#' Letra de sección tal como la publica la TGSS en ese periodo ("0" = sin clasificar → NA)
normalizar_seccion <- function(letra, periodo) {
  letra <- toupper(trimws(as.character(letra)))
  validas <- ifelse(periodo >= cambio_cnae, "^[A-V]$", "^[A-U]$")
  ifelse(mapply(grepl, validas, letra), letra, NA_character_)
}

# Indicadores que dependen de la clasificación de actividad (sectores de
# afiliación y de paro). Sus variaciones no cruzan el cambio de CNAE.
ind_cnae <- c("afil_sector_agricultura", "afil_sector_industria", "afil_sector_construccion", "afil_sector_servicios",
              "paro_agricultura", "paro_industria", "paro_construccion", "paro_servicios")

regimen_seccion <- function(des) {
  des <- toupper(des)
  dplyr::case_when(grepl("AUTONOM", des) ~ "autonomos",
                   grepl("GENERAL", des) ~ "general",
                   TRUE ~ NA_character_)        # Mar y Carbón quedan fuera
}
