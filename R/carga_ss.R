# ══════════════════════════════════════════════════════════════════════
#  UTILIDADES COMUNES DE DESCARGA (Seguridad Social y SEPE)
#  Los datos de la Seguridad Social salen de sus consultas de datos
#  abiertos (PXWeb): ver R/carga_pxweb.R.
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
#' fichero, lo procesa con `procesar(ruta)`, guarda el .rds y borra el original.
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
