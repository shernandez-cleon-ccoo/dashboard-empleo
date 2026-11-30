# ══════════════════════════════════════════════════════════════════════
#  SECCIONES DE ACTIVIDAD ARMONIZADAS (CNAE-2009 ↔ CNAE-2025)
#  Hasta 2025 la TGSS publica en CNAE-2009 (secciones A-U) y desde 2026 en
#  CNAE-2025 (A-V). Las letras de los servicios cambian de significado
#  (la J de 2009 se divide en J y K; K de 2009 pasa a ser L, etc.). Para
#  que cada sección sea comparable en el tiempo se usan 21 grupos comunes.
# ══════════════════════════════════════════════════════════════════════

secciones_armonizadas <- tibble::tribble(
  ~seccion, ~etiqueta_seccion,
  "A",  "Agricultura, ganadería y pesca",
  "B",  "Industrias extractivas",
  "C",  "Industria manufacturera",
  "D",  "Energía eléctrica y gas",
  "E",  "Agua, saneamiento y residuos",
  "F",  "Construcción",
  "G",  "Comercio",
  "H",  "Transporte y almacenamiento",
  "I",  "Hostelería",
  "JK", "Información y comunicaciones",
  "L",  "Finanzas y seguros",
  "M",  "Actividades inmobiliarias",
  "N",  "Actividades profesionales y técnicas",
  "O",  "Actividades administrativas y auxiliares",
  "P",  "Administración Pública y defensa",
  "Q",  "Educación",
  "R",  "Sanidad y servicios sociales",
  "S",  "Actividades artísticas y recreativas",
  "T",  "Otros servicios",
  "U",  "Hogares (personal doméstico)",
  "V",  "Organismos extraterritoriales"
)

# CNAE-2009 → grupo común
de_cnae2009 <- c(A = "A", B = "B", C = "C", D = "D", E = "E", F = "F", G = "G", H = "H", I = "I",
                 J = "JK", K = "L", L = "M", M = "N", N = "O", O = "P", P = "Q", Q = "R", R = "S",
                 S = "T", T = "U", U = "V")

#' Devuelve el grupo común de sección. Los periodos desde 2026 están en CNAE-2025.
armonizar_seccion <- function(letra, periodo) {
  letra <- toupper(trimws(as.character(letra)))
  cnae2025 <- periodo >= as.Date("2026-01-01")
  out <- ifelse(cnae2025, ifelse(letra %in% c("J", "K"), "JK", letra), unname(de_cnae2009[letra]))
  out[!out %in% secciones_armonizadas$seccion] <- NA_character_   # "0" = sin clasificar
  out
}

regimen_seccion <- function(des) {
  des <- toupper(des)
  dplyr::case_when(grepl("AUTONOM", des) ~ "autonomos",
                   grepl("GENERAL", des) ~ "general",
                   TRUE ~ NA_character_)        # Mar y Carbón quedan fuera
}
