# ══════════════════════════════════════════════════════════════════════
#  PANEL ARMONIZADO: agrega provincias → CCAA → España, calcula
#  indicadores derivados y variaciones.
# ══════════════════════════════════════════════════════════════════════

# sentido = +1 si subir es buena noticia (verde), -1 si es mala (rojo), 0 neutro
catalogo_indicadores <- tibble::tribble(
  ~id,                    ~etiqueta,                                         ~grupo,          ~fuente, ~tipo,   ~sentido, ~dec,
  "afiliacion",           "Afiliación media",                                "Afiliación",    "TGSS",  "nivel",  1, 0,
  "afil_extranjera",      "Afiliación extranjera",                           "Afiliación",    "TGSS",  "nivel",  1, 0,
  "peso_extranjeros_afil","Peso de la afiliación extranjera (%)",            "Afiliación",    "TGSS",  "ratio",  0, 2,
  "afil_rg_agricultura",  "Afiliación R. General · Agricultura",             "Afiliación",    "TGSS",  "nivel",  1, 0,
  "afil_rg_industria",    "Afiliación R. General · Industria",               "Afiliación",    "TGSS",  "nivel",  1, 0,
  "afil_rg_construccion", "Afiliación R. General · Construcción",            "Afiliación",    "TGSS",  "nivel",  1, 0,
  "afil_rg_servicios",    "Afiliación R. General · Servicios",               "Afiliación",    "TGSS",  "nivel",  1, 0,
  "paro",                 "Paro registrado",                                 "Paro",          "SEPE",  "nivel", -1, 0,
  "paro_mujeres",         "Paro registrado · Mujeres",                       "Paro",          "SEPE",  "nivel", -1, 0,
  "paro_hombres",         "Paro registrado · Hombres",                       "Paro",          "SEPE",  "nivel", -1, 0,
  "paro_menores25",       "Paro registrado · Menores de 25 años",            "Paro",          "SEPE",  "nivel", -1, 0,
  "paro_25ymas",          "Paro registrado · 25 años y más",                 "Paro",          "SEPE",  "nivel", -1, 0,
  "peso_mujeres_paro",    "Peso de las mujeres en el paro (%)",              "Paro",          "SEPE",  "ratio",  0, 2,
  "peso_menores25_paro",  "Peso de menores de 25 años en el paro (%)",       "Paro",          "SEPE",  "ratio",  0, 2,
  "paro_agricultura",     "Paro registrado · Agricultura",                   "Paro",          "SEPE",  "nivel", -1, 0,
  "paro_industria",       "Paro registrado · Industria",                     "Paro",          "SEPE",  "nivel", -1, 0,
  "paro_construccion",    "Paro registrado · Construcción",                  "Paro",          "SEPE",  "nivel", -1, 0,
  "paro_servicios",       "Paro registrado · Servicios",                     "Paro",          "SEPE",  "nivel", -1, 0,
  "paro_sin_empleo",      "Paro registrado · Sin empleo anterior",           "Paro",          "SEPE",  "nivel", -1, 0,
  "tasa_paro_aprox",      "Tasa de paro registrado aprox. (%)",              "Conjuntos",     "TGSS+SEPE", "ratio", -1, 2,
  "afil_por_parado",      "Personas afiliadas por persona en paro",          "Conjuntos",     "TGSS+SEPE", "ratio",  1, 2,
  "contratos",            "Contratos registrados",                           "Contratación",  "SEPE",  "nivel",  0, 0,
  "contratos_indefinidos","Contratos indefinidos",                           "Contratación",  "SEPE",  "nivel",  1, 0,
  "contratos_temporales", "Contratos temporales",                            "Contratación",  "SEPE",  "nivel",  0, 0,
  "temporalidad",         "Temporalidad de la contratación (%)",             "Contratación",  "SEPE",  "ratio", -1, 2,
  "altas",                "Altas en afiliación",                             "Flujos",        "TGSS",  "nivel",  0, 0,
  "bajas",                "Bajas en afiliación",                             "Flujos",        "TGSS",  "nivel",  0, 0,
  "saldo_altas_bajas",    "Saldo altas − bajas",                             "Flujos",        "TGSS",  "saldo",  1, 0,
  "prestaciones",         "Personas beneficiarias de prestaciones",          "Prestaciones",  "SEPE",  "nivel",  0, 0,
  "prest_contributiva",   "Prestación contributiva",                         "Prestaciones",  "SEPE",  "nivel",  0, 0,
  "prest_subsidio",       "Subsidio",                                        "Prestaciones",  "SEPE",  "nivel",  0, 0,
  "prest_rai",            "Renta Activa de Inserción",                       "Prestaciones",  "SEPE",  "nivel",  0, 0,
  "prest_agraria",        "Subsidio agrario",                                "Prestaciones",  "SEPE",  "nivel",  0, 0,
  "beneficiarias_sobre_paro", "Personas beneficiarias sobre paro registrado (%)", "Prestaciones", "SEPE", "ratio", 1, 2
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
      tasa_paro_aprox  = 100 * div(paro, paro + col("afiliacion")),
      afil_por_parado  = div(col("afiliacion"), paro),
      peso_extranjeros_afil = 100 * div(col("afil_extranjera"), col("afiliacion")),
      contratos    = col("contratos_indefinidos") + col("contratos_temporales"),
      temporalidad = 100 * div(col("contratos_temporales"), contratos),
      altas = altas_tot,
      bajas = bajas_tot,
      saldo_altas_bajas = altas - bajas,
      prestaciones = suma(col("prest_contributiva"), col("prest_subsidio"), col("prest_rai"), col("prest_agraria")),
      beneficiarias_sobre_paro = 100 * div(prestaciones, paro)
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
    dplyr::filter(!is.na(valor))
}

construir_panel <- function(lista_fuentes) {
  panel_prov <- dplyr::bind_rows(lista_fuentes) |>
    dplyr::filter(!is.na(periodo), !is.na(cod_prov)) |>
    quitar_duplicados(periodo, cod_prov, indicador)

  panel <- panel_prov |>
    agregar_territorios() |>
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

  list(panel = panel, disponibilidad = disponibilidad)
}
