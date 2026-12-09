# ══════════════════════════════════════════════════════════════════════
#  PANEL ARMONIZADO: agrega provincias → CCAA → España, calcula
#  indicadores derivados y variaciones.
# ══════════════════════════════════════════════════════════════════════

# sentido = +1 si subir es buena noticia (verde), -1 si es mala (rojo), 0 neutro
# sentido = +1 si subir es buena noticia (verde), -1 si es mala (rojo), 0 neutro
# nivel_min = "prov" si hay dato por provincia, "ccaa" si solo por comunidad
catalogo_indicadores <- tibble::tribble(
  ~id,                         ~etiqueta,                                        ~grupo,         ~tipo,   ~sentido, ~dec, ~nivel_min,
  "afiliacion",                "Afiliación media",                               "Afiliación",   "nivel",  1, 0, "prov",
  "afil_mujeres",              "Afiliación · Mujeres",                           "Afiliación",   "nivel",  1, 0, "prov",
  "afil_hombres",              "Afiliación · Hombres",                           "Afiliación",   "nivel",  1, 0, "prov",
  "peso_mujeres_afil",         "Peso de las mujeres en la afiliación (%)",       "Afiliación",   "ratio",  0, 1, "prov",
  "afil_general",              "Afiliación · Régimen General",                   "Afiliación",   "nivel",  1, 0, "prov",
  "afil_autonomos",            "Afiliación · Autónomos/as",                      "Afiliación",   "nivel",  1, 0, "prov",
  "peso_autonomos_afil",       "Peso de autónomos/as en la afiliación (%)",      "Afiliación",   "ratio",  0, 1, "prov",
  "afil_rg_sin_se",            "Régimen General sin sistemas especiales",       "Afiliación",   "nivel",  1, 0, "prov",
  "afil_ctr_indef_perm",       "Indefinidos permanentes",                       "Afiliación",   "nivel",  1, 0, "prov",
  "afil_ctr_fijo_disc",        "Fijos discontinuos",                            "Afiliación",   "nivel",  1, 0, "prov",
  "afil_ctr_temporal",         "Temporales",                                    "Afiliación",   "nivel",  1, 0, "prov",
  "afil_ctr_otros",            "Otros contratos",                               "Afiliación",   "nivel",  1, 0, "prov",
  "afil_ctr_total",            "R. General por tipo de contrato (total)",       "Afiliación",   "nivel",  1, 0, "prov",
  "peso_temporal_afil",        "Afiliación temporal sobre el Régimen General sin S.E. (%)", "Afiliación", "ratio", -1, 1, "prov",
  "peso_fijo_disc_afil",       "Fijos discontinuos sobre el Régimen General sin S.E. (%)", "Afiliación", "ratio", 0, 1, "prov",
  "afil_extranjera",           "Afiliación extranjera",                          "Afiliación",   "nivel",  1, 0, "prov",
  "peso_extranjeros_afil",     "Peso de la afiliación extranjera (%)",           "Afiliación",   "ratio",  0, 1, "prov",
  "afil_ext_ue",               "Afiliación extranjera · Unión Europea",          "Afiliación",   "nivel",  1, 0, "prov",
  "afil_ext_no_ue",            "Afiliación extranjera · Fuera de la UE",         "Afiliación",   "nivel",  1, 0, "prov",
  "afil_ext_mujeres",          "Afiliación extranjera · Mujeres",                "Afiliación",   "nivel",  1, 0, "prov",
  "peso_mujeres_afil_ext",     "Peso de las mujeres en la afiliación extranjera (%)", "Afiliación", "ratio", 0, 1, "prov",
  "afil_ext_hombres",          "Afiliación extranjera · Hombres",                "Afiliación",   "nivel",  1, 0, "prov",
  "afil_ext_ue_mujeres",       "Afiliación extranjera · UE · Mujeres",           "Afiliación",   "nivel",  1, 0, "prov",
  "afil_ext_ue_hombres",       "Afiliación extranjera · UE · Hombres",           "Afiliación",   "nivel",  1, 0, "prov",
  "afil_ext_no_ue_mujeres",    "Afiliación extranjera · Fuera de la UE · Mujeres", "Afiliación", "nivel",  1, 0, "prov",
  "afil_ext_no_ue_hombres",    "Afiliación extranjera · Fuera de la UE · Hombres", "Afiliación", "nivel",  1, 0, "prov",
  "peso_mujeres_ext_ue",       "Peso de las mujeres en la afiliación extranjera de la UE (%)", "Afiliación", "ratio", 0, 1, "prov",
  "peso_mujeres_ext_no_ue",    "Peso de las mujeres en la afiliación extranjera de fuera de la UE (%)", "Afiliación", "ratio", 0, 1, "prov",
  "afil_ext_autonomos",        "Afiliación extranjera · Autónomos/as",           "Afiliación",   "nivel",  1, 0, "prov",
  "peso_ext_autonomos",        "Peso de las personas extranjeras entre autónomos/as (%)", "Afiliación", "ratio", 0, 1, "prov",
  "altas_general", "Altas · R. General (sin S.E.)", "Afiliación", "nivel", 1, 0, "prov",
  "bajas_general", "Bajas · R. General (sin S.E.)", "Afiliación", "nivel", -1, 0, "prov",
  "fin_general", "Afiliación a último día · R. General (sin S.E.)", "Afiliación", "nivel", 1, 0, "prov",
  "altas_agrario", "Altas · S.E. Agrario", "Afiliación", "nivel", 1, 0, "prov",
  "bajas_agrario", "Bajas · S.E. Agrario", "Afiliación", "nivel", -1, 0, "prov",
  "fin_agrario", "Afiliación a último día · S.E. Agrario", "Afiliación", "nivel", 1, 0, "prov",
  "altas_hogar", "Altas · S.E. Hogar", "Afiliación", "nivel", 1, 0, "prov",
  "bajas_hogar", "Bajas · S.E. Hogar", "Afiliación", "nivel", -1, 0, "prov",
  "fin_hogar", "Afiliación a último día · S.E. Hogar", "Afiliación", "nivel", 1, 0, "prov",
  "altas_autonomos", "Altas · Autónomos/as", "Afiliación", "nivel", 1, 0, "prov",
  "bajas_autonomos", "Bajas · Autónomos/as", "Afiliación", "nivel", -1, 0, "prov",
  "fin_autonomos", "Afiliación a último día · Autónomos/as", "Afiliación", "nivel", 1, 0, "prov",
  "altas_mar", "Altas · Mar", "Afiliación", "nivel", 1, 0, "prov",
  "bajas_mar", "Bajas · Mar", "Afiliación", "nivel", -1, 0, "prov",
  "fin_mar", "Afiliación a último día · Mar", "Afiliación", "nivel", 1, 0, "prov",
  "altas_carbon", "Altas · Carbón", "Afiliación", "nivel", 1, 0, "prov",
  "bajas_carbon", "Bajas · Carbón", "Afiliación", "nivel", -1, 0, "prov",
  "fin_carbon", "Afiliación a último día · Carbón", "Afiliación", "nivel", 1, 0, "prov",
  "altas_total", "Altas · Total", "Afiliación", "nivel", 1, 0, "prov",
  "bajas_total", "Bajas · Total", "Afiliación", "nivel", -1, 0, "prov",
  "fin_total", "Afiliación a último día · Total", "Afiliación", "nivel", 1, 0, "prov",
  "afil_sector_agricultura",   "Afiliación · Agricultura",                       "Afiliación",   "nivel",  1, 0, "prov",
  "afil_sector_industria",     "Afiliación · Industria",                         "Afiliación",   "nivel",  1, 0, "prov",
  "afil_sector_construccion",  "Afiliación · Construcción",                      "Afiliación",   "nivel",  1, 0, "prov",
  "afil_sector_servicios",     "Afiliación · Servicios",                         "Afiliación",   "nivel",  1, 0, "prov",
  "paro",                      "Paro registrado",                                "Paro",         "nivel", -1, 0, "prov",
  "paro_mujeres",              "Paro registrado · Mujeres",                      "Paro",         "nivel", -1, 0, "prov",
  "paro_hombres",              "Paro registrado · Hombres",                      "Paro",         "nivel", -1, 0, "prov",
  "peso_mujeres_paro",         "Peso de las mujeres en el paro (%)",             "Paro",         "ratio",  0, 1, "prov",
  "paro_menores25",            "Paro registrado · Menores de 25 años",           "Paro",         "nivel", -1, 0, "prov",
  "paro_25ymas",               "Paro registrado · 25 años y más",                "Paro",         "nivel", -1, 0, "prov",
  "peso_menores25_paro",       "Peso de menores de 25 años en el paro (%)",      "Paro",         "ratio",  0, 1, "prov",
  "paro_espanoles",            "Paro registrado · Españoles/as",                 "Paro",         "nivel", -1, 0, "prov",
  "paro_extranjeros",          "Paro registrado · Extranjeros/as",               "Paro",         "nivel", -1, 0, "prov",
  "peso_extranjeros_paro",     "Peso de extranjeros/as en el paro (%)",          "Paro",         "ratio",  0, 1, "prov",
  "paro_ext_comunitario",      "Paro extranjero · País comunitario",             "Paro",         "nivel", -1, 0, "ccaa",
  "paro_ext_extracomunitario", "Paro extranjero · País extracomunitario",        "Paro",         "nivel", -1, 0, "ccaa",
  "paro_agricultura",          "Paro registrado · Agricultura",                  "Paro",         "nivel", -1, 0, "prov",
  "paro_industria",            "Paro registrado · Industria",                    "Paro",         "nivel", -1, 0, "prov",
  "paro_construccion",         "Paro registrado · Construcción",                 "Paro",         "nivel", -1, 0, "prov",
  "paro_servicios",            "Paro registrado · Servicios",                    "Paro",         "nivel", -1, 0, "prov",
  "paro_sin_empleo",           "Paro registrado · Sin empleo anterior",          "Paro",         "nivel", -1, 0, "prov",
  "contratos",                 "Contratos registrados",                          "Contratación", "nivel",  0, 0, "prov",
  "contratos_indefinidos",     "Contratos indefinidos",                          "Contratación", "nivel",  1, 0, "prov",
  "contratos_temporales",      "Contratos temporales",                           "Contratación", "nivel",  0, 0, "prov",
  "peso_indefinidos",          "Contratos indefinidos sobre el total (%)",       "Contratación", "ratio",  1, 1, "prov",
  "temporalidad",              "Temporalidad de la contratación (%)",            "Contratación", "ratio", -1, 1, "prov",
  "altas",                     "Altas en afiliación",                            "Flujos",       "nivel",  0, 0, "prov",
  "bajas",                     "Bajas en afiliación",                            "Flujos",       "nivel",  0, 0, "prov",
  "saldo_altas_bajas",         "Saldo altas − bajas",                            "Flujos",       "saldo",  1, 0, "prov",
  "prestaciones",              "Personas beneficiarias de prestaciones",         "Prestaciones", "nivel",  0, 0, "prov",
  "prest_contributiva",        "Prestación contributiva",                        "Prestaciones", "nivel",  0, 0, "prov",
  "prest_subsidio",            "Subsidio",                                       "Prestaciones", "nivel",  0, 0, "prov",
  "prest_rai",                 "Renta Activa de Inserción",                      "Prestaciones", "nivel",  0, 0, "prov",
  "prest_agraria",             "Subsidio agrario",                               "Prestaciones", "nivel",  0, 0, "prov",
  "peso_contributiva",         "Peso de la prestación contributiva (%)",         "Prestaciones", "ratio", 0, 1, "prov",
  "afil_menores25",            "Afiliación · Menores de 25 años",                "Afiliación",   "nivel",  1, 0, "prov",
  "afil_25_54",                "Afiliación · De 25 a 54 años",                   "Afiliación",   "nivel",  1, 0, "prov",
  "afil_55ymas",               "Afiliación · 55 años y más",                     "Afiliación",   "nivel",  1, 0, "prov",
  "afil_25ymas",               "Afiliación · 25 años y más",                     "Afiliación",   "nivel",  1, 0, "prov",
  "afil_edad_total",           "Afiliación (tabla por edad)",                    "Afiliación",   "nivel",  1, 0, "prov",
  "peso_menores25_afil",       "Peso de menores de 25 años en la afiliación (%)", "Afiliación",  "ratio",  0, 1, "prov",
  "peso_55ymas_afil",          "Peso de 55 años y más en la afiliación (%)",     "Afiliación",   "ratio",  0, 1, "prov",
  "afil_rg_completa",          "Régimen General · Jornada completa",             "Afiliación",   "nivel",  1, 0, "prov",
  "afil_rg_parcial",           "Régimen General · Jornada parcial",              "Afiliación",   "nivel",  0, 0, "prov",
  "afil_rg_completa_mujeres",  "Jornada completa · Mujeres",                     "Afiliación",   "nivel",  1, 0, "prov",
  "afil_rg_parcial_mujeres",   "Jornada parcial · Mujeres",                      "Afiliación",   "nivel",  0, 0, "prov",
  "afil_rg_completa_hombres",  "Jornada completa · Hombres",                     "Afiliación",   "nivel",  1, 0, "prov",
  "afil_rg_parcial_hombres",   "Jornada parcial · Hombres",                      "Afiliación",   "nivel",  0, 0, "prov",
  "peso_parcial_afil",         "Jornada parcial (% del R. General con jornada)", "Afiliación",   "ratio", -1, 1, "prov",
  "peso_parcial_mujeres",      "Jornada parcial entre las mujeres (%)",          "Afiliación",   "ratio", -1, 1, "prov",
  "peso_parcial_hombres",      "Jornada parcial entre los hombres (%)",          "Afiliación",   "ratio", -1, 1, "prov",
  "peso_mujeres_parcial",      "Peso de las mujeres en la jornada parcial (%)",  "Afiliación",   "ratio",  0, 1, "prov",
  "afil_sea_activos",          "S.E. Agrario · Activos",                         "Afiliación",   "nivel",  1, 0, "prov",
  "afil_sea_inactivos",        "S.E. Agrario · Inactivos",                       "Afiliación",   "nivel",  0, 0, "prov",
  "peso_inactivos_sea",        "Inactivos en el S.E. Agrario (%)",               "Afiliación",   "ratio",  0, 1, "prov"
)

regimenes_flujos <- c(general = "Régimen General", agrario = "S.E. Agrario", hogar = "S.E. Hogar",
                      autonomos = "Autónomos", mar = "Mar", carbon = "Carbón")

#' Agrega el panel provincial a todos los territorios. Si a un territorio le
#' falta alguna provincia en un mes/indicador, el agregado queda en NA para
#' no publicar totales incompletos.
agregar_territorios <- function(panel_prov) {
  n_esperado <- dplyr::count(pertenencia, id, name = "n_esp")
  panel_prov |>
    dplyr::inner_join(pertenencia, by = "cod_prov", relationship = "many-to-many") |>
    dplyr::group_by(id, periodo, indicador) |>
    dplyr::summarise(n = sum(!is.na(valor)), valor = sum(valor, na.rm = TRUE), .groups = "drop") |>
    dplyr::left_join(n_esperado, by = "id") |>
    dplyr::mutate(valor = dplyr::if_else(n == n_esp, valor, NA_real_)) |>
    dplyr::select(id, periodo, indicador, valor)
}

calcular_derivados <- function(panel_terr) {
  ancho <- panel_terr |> tidyr::pivot_wider(names_from = indicador, values_from = valor)
  col <- function(n) if (n %in% names(ancho)) ancho[[n]] else rep(NA_real_, nrow(ancho))
  div <- function(a, b) dplyr::if_else(!is.na(b) & b != 0, a / b, NA_real_)
  suma <- function(...) { m <- cbind(...); ifelse(rowSums(is.na(m)) == ncol(m), NA_real_, rowSums(m, na.rm = TRUE)) }

  regs <- names(regimenes_flujos)
  altas_tot <- do.call(suma, lapply(paste0("altas_", regs), col))
  bajas_tot <- do.call(suma, lapply(paste0("bajas_", regs), col))
  ancho <- ancho |>
    dplyr::mutate(
      paro           = col("paro_h_menores25") + col("paro_m_menores25") + col("paro_h_25ymas") + col("paro_m_25ymas"),
      paro_mujeres   = col("paro_m_menores25") + col("paro_m_25ymas"),
      paro_hombres   = col("paro_h_menores25") + col("paro_h_25ymas"),
      paro_menores25 = col("paro_h_menores25") + col("paro_m_menores25"),
      paro_25ymas    = col("paro_h_25ymas") + col("paro_m_25ymas"),
      peso_mujeres_paro   = 100 * div(paro_mujeres, paro),
      peso_menores25_paro = 100 * div(paro_menores25, paro),
      peso_extranjeros_afil = 100 * div(col("afil_extranjera"), col("afiliacion")),
      peso_mujeres_afil   = 100 * div(col("afil_mujeres"), col("afil_mujeres") + col("afil_hombres")),
      peso_autonomos_afil = 100 * div(col("afil_autonomos"), col("afiliacion")),
      peso_temporal_afil = 100 * div(col("afil_ctr_temporal"), col("afil_rg_sin_se")),
      peso_fijo_disc_afil = 100 * div(col("afil_ctr_fijo_disc"), col("afil_rg_sin_se")),
      peso_mujeres_afil_ext = 100 * div(col("afil_ext_mujeres"), col("afil_extranjera")),
      peso_mujeres_ext_ue    = 100 * div(col("afil_ext_ue_mujeres"), col("afil_ext_ue")),
      peso_mujeres_ext_no_ue = 100 * div(col("afil_ext_no_ue_mujeres"), col("afil_ext_no_ue")),
      peso_ext_autonomos     = 100 * div(col("afil_ext_autonomos"), col("afil_autonomos")),
      altas_total = col("altas_general") + col("altas_agrario") + col("altas_hogar") + col("altas_autonomos") + col("altas_mar") + col("altas_carbon"),
      bajas_total = col("bajas_general") + col("bajas_agrario") + col("bajas_hogar") + col("bajas_autonomos") + col("bajas_mar") + col("bajas_carbon"),
      fin_total   = col("fin_general") + col("fin_agrario") + col("fin_hogar") + col("fin_autonomos") + col("fin_mar") + col("fin_carbon"),
      paro_espanoles        = paro - col("paro_extranjeros"),
      peso_extranjeros_paro = 100 * div(col("paro_extranjeros"), paro),
      peso_indefinidos      = 100 * div(col("contratos_indefinidos"), col("contratos_indefinidos") + col("contratos_temporales")),
      contratos    = col("contratos_indefinidos") + col("contratos_temporales"),
      temporalidad = 100 * div(col("contratos_temporales"), contratos),
      altas = altas_tot,
      bajas = bajas_tot,
      saldo_altas_bajas = altas - bajas,
      prestaciones = suma(col("prest_contributiva"), col("prest_subsidio"), col("prest_rai"), col("prest_agraria")),
      peso_contributiva = 100 * div(col("prest_contributiva"), prestaciones),
      # Edad (todos los regímenes) y jornada (Régimen General, sin fijos discontinuos ni formación)
      afil_25ymas = col("afil_25_54") + col("afil_55ymas"),
      peso_menores25_afil = 100 * div(col("afil_menores25"), col("afil_edad_total")),
      peso_55ymas_afil    = 100 * div(col("afil_55ymas"), col("afil_edad_total")),
      peso_parcial_afil   = 100 * div(col("afil_rg_parcial"), col("afil_rg_parcial") + col("afil_rg_completa")),
      peso_parcial_mujeres = 100 * div(col("afil_rg_parcial_mujeres"), col("afil_rg_parcial_mujeres") + col("afil_rg_completa_mujeres")),
      peso_parcial_hombres = 100 * div(col("afil_rg_parcial_hombres"), col("afil_rg_parcial_hombres") + col("afil_rg_completa_hombres")),
      peso_mujeres_parcial = 100 * div(col("afil_rg_parcial_mujeres"), col("afil_rg_parcial")),
      peso_inactivos_sea  = 100 * div(col("afil_sea_inactivos"), col("afil_sea_activos") + col("afil_sea_inactivos"))
    )

  ancho |>
    tidyr::pivot_longer(-c(id, periodo), names_to = "indicador", values_to = "valor") |>
    dplyr::filter(!is.na(valor))
}

#' Variaciones mensual e interanual (absolutas y %), media móvil de 12 meses.
#' Para ratios la variación relevante es en puntos (var_*_abs).
calcular_variaciones <- function(panel) {
  panel |>
    dplyr::group_by(id, indicador) |>
    tidyr::complete(periodo = seq(min(periodo), max(periodo), by = "month")) |>
    dplyr::arrange(periodo, .by_group = TRUE) |>
    dplyr::mutate(
      var_m_abs = valor - dplyr::lag(valor, 1),
      var_m_pct = 100 * var_m_abs / abs(dplyr::lag(valor, 1)),
      var_a_abs = valor - dplyr::lag(valor, 12),
      var_a_pct = 100 * var_a_abs / abs(dplyr::lag(valor, 12)),
      mm12      = as.numeric(stats::filter(valor, rep(1 / 12, 12), sides = 1))
    ) |>
    dplyr::ungroup() |>
    # Sectores: no se comparan periodos con CNAE distinta (CNAE-2009 hasta 2025, CNAE-2025 desde 2026)
    dplyr::mutate(
      cruza_m  = indicador %in% ind_cnae & periodo == cambio_cnae,
      cruza_a  = indicador %in% ind_cnae & periodo >= cambio_cnae & periodo < seq(cambio_cnae, by = "12 months", length.out = 2)[2],
      cruza_mm = indicador %in% ind_cnae & periodo >= cambio_cnae & periodo < seq(cambio_cnae, by = "11 months", length.out = 2)[2],
      dplyr::across(c(var_m_abs, var_m_pct), ~ dplyr::if_else(cruza_m, NA_real_, .x)),
      dplyr::across(c(var_a_abs, var_a_pct), ~ dplyr::if_else(cruza_a, NA_real_, .x)),
      mm12 = dplyr::if_else(cruza_mm, NA_real_, mm12)) |>
    dplyr::select(-cruza_m, -cruza_a, -cruza_mm) |>
    dplyr::filter(!is.na(valor))
}

construir_panel <- function(lista_fuentes) {
  todo <- dplyr::bind_rows(lista_fuentes)
  for (v in c("id", "seccion", "regimen")) if (!v %in% names(todo)) todo[[v]] <- NA_character_

  # Detalle por sección de actividad (tabla aparte): agregado a territorios
  secciones <- todo |>
    dplyr::filter(indicador %in% c("sec_total", "sec_ext"), !is.na(cod_prov)) |>
    dplyr::inner_join(pertenencia, by = "cod_prov", relationship = "many-to-many") |>
    dplyr::group_by(id = id.y, periodo, seccion, regimen, indicador) |>
    dplyr::summarise(valor = sum(valor, na.rm = TRUE), .groups = "drop") |>
    tidyr::pivot_wider(names_from = indicador, values_from = valor) |>
    dplyr::rename(dplyr::any_of(c(total = "sec_total", extranjera = "sec_ext")))
  todo <- dplyr::filter(todo, !indicador %in% c("sec_total", "sec_ext"))

  panel_prov <- todo |>
    dplyr::filter(!is.na(periodo), !is.na(cod_prov)) |>
    dplyr::select(periodo, cod_prov, indicador, valor) |>
    quitar_duplicados(periodo, cod_prov, indicador)

  # Datos que solo existen por comunidad: se suman a España si están las 19
  panel_ccaa <- todo |>
    dplyr::filter(!is.na(periodo), is.na(cod_prov), !is.na(id)) |>
    dplyr::select(id, periodo, indicador, valor) |>
    quitar_duplicados(id, periodo, indicador)
  if (nrow(panel_ccaa)) {
    panel_ccaa <- dplyr::bind_rows(
      panel_ccaa,
      panel_ccaa |>
        dplyr::group_by(periodo, indicador) |>
        dplyr::summarise(n = sum(!is.na(valor)), valor = sum(valor, na.rm = TRUE), .groups = "drop") |>
        dplyr::filter(n == 19) |>
        dplyr::transmute(id = "ES", periodo, indicador, valor)
    )
  }

  panel <- panel_prov |>
    agregar_territorios() |>
    dplyr::bind_rows(panel_ccaa) |>
    calcular_derivados() |>
    calcular_variaciones() |>
    dplyr::left_join(dplyr::select(catalogo_indicadores, id_ind = id, tipo), by = c("indicador" = "id_ind")) |>
    dplyr::mutate(var_m_pct = dplyr::if_else(tipo %in% c("ratio", "saldo"), NA_real_, var_m_pct),
                  var_a_pct = dplyr::if_else(tipo %in% c("ratio", "saldo"), NA_real_, var_a_pct)) |>
    dplyr::select(-tipo)

  disponibilidad <- panel |>
    dplyr::filter(id == "ES") |>
    dplyr::group_by(indicador) |>
    dplyr::summarise(desde = min(periodo), hasta = max(periodo), .groups = "drop")

  list(panel = panel, disponibilidad = disponibilidad, secciones = secciones)
}
