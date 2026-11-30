# ══════════════════════════════════════════════════════════════════════
#  HISTÓRICO DE AFILIACIÓN TOTAL Y EXTRANJERA (desde 2012)
#  CSV: Periodo;Provincia;Extranjera;Total (números en formato español).
#  Solo rellena los meses que no traen los ficheros anuales descargados:
#  en construir_panel() mandan los datos descargados si hay solapamiento.
# ══════════════════════════════════════════════════════════════════════

cargar_historico <- function(ruta = ruta_historico) {
  if (!file.exists(ruta)) {
    message("   (sin histórico en ", ruta, ")")
    return(NULL)
  }
  message("▶ Histórico de afiliación · ", basename(ruta))
  h <- utils::read.csv2(ruta, colClasses = "character", fileEncoding = "UTF-8-BOM")
  names(h) <- tolower(names(h))
  h |>
    dplyr::transmute(periodo = normalizar_periodo(periodo),
                     cod_prov = cod_prov_desde(provincia),
                     afil_extranjera = parse_num(extranjera),
                     afiliacion = parse_num(total)) |>
    dplyr::filter(!is.na(periodo), !is.na(cod_prov)) |>
    tidyr::pivot_longer(c(afil_extranjera, afiliacion), names_to = "indicador", values_to = "valor") |>
    dplyr::filter(!is.na(valor))
}
