# ══════════════════════════════════════════════════════════════════════
#  CONFIGURACIÓN DE FUENTES
#  Único sitio que hay que tocar cuando la TGSS o el SEPE cambien enlaces
#  o nombres de pestañas.
# ══════════════════════════════════════════════════════════════════════

# ── Seguridad Social: afiliación media ───────────────────────────────
urls_ss_afiliacion <- list(
  "2022" = "https://www.seg-social.es/wps/wcm/connect/wss/23367054-1fe5-41b2-880b-d30a7123ab49/Afiliación+2022.xlsx?MOD=AJPERES",
  "2023" = "https://www.seg-social.es/wps/wcm/connect/wss/48862fc6-c5d8-4947-bfe8-8de5f2485f5f/Afiliación+2023.xlsx?MOD=AJPERES",
  "2024" = "https://www.seg-social.es/wps/wcm/connect/wss/0de70d6f-8b39-4468-acaf-88d3a61a1f9a/Afiliación+2024.xlsx?MOD=AJPERES",
  "2025" = "https://www.seg-social.es/wps/wcm/connect/wss/426ff44b-aea3-4c72-adbe-e46a35bb2ca4/Afiliación+2025.xlsx?MOD=AJPERES",
  "2026" = "https://www.seg-social.es/wps/wcm/connect/wss/5c0b48bd-a31d-4fad-a4d4-e0ad3a3decbe/Afiliaci%C3%B3n+2026_CNAE25.xlsx?MOD=AJPERES"
)

# ── Seguridad Social: afiliación de personas extranjeras ─────────────
urls_ss_extranjeros <- list(
  "2022" = "https://www.seg-social.es/wps/wcm/connect/wss/d8151203-08bf-4fdc-831f-c40178dfb634/Afiliaci%C3%B3nMediosExtranjeros2022completo.xlsx?MOD=AJPERES",
  "2023" = "https://www.seg-social.es/wps/wcm/connect/wss/94050e1b-93bd-4b8e-a32c-e8bae8c3df95/Afiliaci%C3%B3n+Medios+Extranjeros+2023.xlsx?MOD=AJPERES",
  "2024" = "https://www.seg-social.es/wps/wcm/connect/wss/e4bc5a44-2be1-4092-907f-71cc6a9c88f4/Afiliaci%C3%B3n+Medios+Extranjeros+2024.xlsx?MOD=AJPERES",
  "2025" = "https://www.seg-social.es/wps/wcm/connect/wss/8b509801-436b-4087-9eff-a5e3093f4dbe/Afiliaci%C3%B3n+Medios+Extranjeros+2025.xlsx?MOD=AJPERES",
  "2026" = "https://www.seg-social.es/wps/wcm/connect/wss/b9295e58-37cc-42f2-9fb3-93c8ed99141b/Afiliaci%C3%B3n+Medios+Extranjeros+2026_CNAE25.xlsx?MOD=AJPERES"
)

# ── Seguridad Social: altas y bajas ──────────────────────────────────
# OJO: el fichero del año en curso cambia de nombre cada mes
# (p. ej. "...Gen-03-2026.xls"). Hay que actualizar este enlace a mano.
urls_ss_altas_bajas <- list(
  "2022" = "https://www.seg-social.es/wps/wcm/connect/wss/75f26c71-f40f-494d-bf1d-7aae6db1d025/Afiliados-altas+y+bajas-Gen-A%C3%B1o+2022.xls?MOD=AJPERES",
  "2023" = "https://www.seg-social.es/wps/wcm/connect/wss/cf22f95f-3270-485e-9610-5b050c7c9200/Afiliados-altas+y+bajas-Gen-A%C3%B1o-2023.xls?MOD=AJPERES",
  "2024" = "https://www.seg-social.es/wps/wcm/connect/wss/dba806cd-6ae7-42ad-b95c-0f8f26142026/Afiliados-altas+y+bajas-Gen-2024.xls?MOD=AJPERES",
  "2025" = "https://www.seg-social.es/wps/wcm/connect/wss/425ec98a-62c7-4da1-a5fc-a401a0754d79/Afiliados-altas+y+bajas-Gen-2025.xls?MOD=AJPERES",
  "2026" = "https://www.seg-social.es/wps/wcm/connect/wss/5940aad8-0b1e-4c78-9e4a-667b1d7b5a30/Afiliados-altas+y+bajas-Gen-03-2026.xls?MOD=AJPERES"
)

# ── Seguridad Social: tablas de datos abiertos (PXWeb) ───────────────
# Consultas guardadas: siempre traen la serie entera hasta el último mes.
# Están en datos.gob.es (catálogo e05072501).
urls_ss_pxweb <- list(
  edad    = "https://w6.seg-social.es/PXWeb/sq/7e49490a-8508-451a-b2c4-c204fe7c1451",  # edad y sexo
  jornada = "https://w6.seg-social.es/PXWeb/sq/adef39b2-bd54-47f5-a387-e08d372c0825",  # R. General: contrato, jornada y sexo
  sea     = "https://w6.seg-social.es/PXWeb/sq/bd578aa1-9638-4f46-991b-a132266d7c48"   # S.E. Agrario: activos e inactivos
)

# ── Seguridad Social: nombres de pestañas por año ────────────────────
hojas_ss <- list(
  "2022" = list(regimen = "DATOS PEST1", actividad = "DATOS PEST567", contrato = "DATOS PEST9", ext_sexo = "DATOS PEST9", ext_act = "DATOS PEST12"),
  "2023" = list(regimen = "DATOS PEST1", actividad = "DATOS PEST567", contrato = "DATOS PEST9", ext_sexo = "DATOS PEST9", ext_act = "DATOS PEST12"),
  "2024" = list(regimen = "DATOS PEST1", actividad = "DATOS PEST567", contrato = "DATOS PEST9", ext_sexo = "DATOS PEST9", ext_act = "DATOS PEST12"),
  "2025" = list(regimen = "Tabla_3_6",   actividad = "Tabla_4_ABC",   contrato = "Tabla_9",     ext_sexo = "Tabla 1",     ext_act = "Tabla 2"),
  "2026" = list(regimen = "Tabla_3_6",   actividad = "Tabla_4_ABC",   contrato = "Tabla_9",     ext_sexo = "Tabla 1",     ext_act = "Tabla 2")
)

# ── Histórico de afiliación total y extranjera (2012 en adelante) ────
# CSV con Periodo;Provincia;Extranjera;Total. Se usa para los meses que no
# cubren los ficheros anuales descargados (antes de 2022).
ruta_historico <- "data/historico_afiliacion.csv"

# ── SEPE: ficheros de avance mensuales ───────────────────────────────
# Mes desde el que se descarga el paro registrado (el histórico de
# afiliación también empieza en 2012).
sepe_desde <- as.Date("2012-01-01")

url_sepe <- function(fecha) {
  anio <- format(fecha, "%Y")
  paste0("https://www.sepe.es/SiteSepe/contenidos/que_es_el_sepe/estadisticas/",
         "datos_avance/datos/datos_", anio, "/Av_sispe_",
         substr(anio, 3, 4), format(fecha, "%m"), ".xls")
}

# Tablas del fichero de avance. La numeración de las páginas cambia entre
# años (p. ej. los contratos por provincia son la PAG 55-56 hasta 2019 y la
# 57-58 después), así que cada tabla se localiza por su título. «hoja» es solo
# la pestaña por defecto si el título no aparece. Las columnas se indican
# como desplazamiento respecto a la columna con los nombres de territorio.
hojas_sepe <- list(
  paro_sexo_edad  = list(hoja = "PAG 35", titulo = "PARO REGISTRADO SEGUN SEXO Y EDAD POR CC"),
  paro_sectores   = list(hoja = "PAG 36", titulo = "PARO REGISTRADO SEGUN SECTOR DE ACTIVIDAD ECONOMICA POR CC"),
  contratos_indef = list(hoja = "PAG 57", titulo = "CONTRATOS INDEFINIDOS POR CC"),
  contratos_temp  = list(hoja = "PAG 58", titulo = "CONTRATOS TEMPORALES POR CC"),
  prestaciones    = list(hoja = "PAG 73", titulo = "BENEFICIARIOS DE PRESTACIONES POR DESEMPLEO POR PROVINCIAS"),
  paro_extranjeros_prov = list(hoja = "PAG 41", titulo = "(EXTRANJEROS) SEGUN SECTOR DE ACTIVIDAD ECONOMICA POR CC"),
  paro_extranjeros_ccaa = list(hoja = "PAG 31", titulo = "PARO REGISTRADO (EXTRANJEROS) POR COMUNIDADES")
)

# Si cambia lo que se extrae de cada fichero, sube la versión: obliga a
# reprocesar toda la caché de data_raw/ en la siguiente actualización.
version_cache <- "v6"
