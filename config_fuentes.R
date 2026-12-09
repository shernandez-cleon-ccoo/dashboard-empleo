# ══════════════════════════════════════════════════════════════════════
#  CONFIGURACIÓN DE FUENTES
#  Único sitio que hay que tocar si la Seguridad Social o el SEPE cambian
#  sus consultas o ficheros. No hay enlaces que cambiar cada año.
# ══════════════════════════════════════════════════════════════════════

# ── Seguridad Social: tablas de datos abiertos (PXWeb) ───────────────
# Consultas guardadas: siempre traen la serie entera hasta el último mes.
# Están en datos.gob.es (catálogo e05072501).
urls_ss_pxweb <- list(
  edad    = "https://w6.seg-social.es/PXWeb/sq/7e49490a-8508-451a-b2c4-c204fe7c1451",  # edad y sexo
  jornada = "https://w6.seg-social.es/PXWeb/sq/adef39b2-bd54-47f5-a387-e08d372c0825",  # R. General: contrato, jornada y sexo
  sea     = "https://w6.seg-social.es/PXWeb/sq/bd578aa1-9638-4f46-991b-a132266d7c48",  # S.E. Agrario: activos e inactivos
  regimen = "https://w6.seg-social.es/PXWeb/sq/a3c32b16-4574-47bd-9b86-67cbe6278766",  # sexo, provincia y régimen
  seccion09 = "https://w6.seg-social.es/PXWeb/sq/e7afe15e-d110-4584-907c-b25235dd3f42",  # sección CNAE-2009 (hasta dic-25)
  seccion25 = "https://w6.seg-social.es/PXWeb/sq/290c3910-0fa8-492a-a968-5ad95ce81e40",  # sección CNAE-2025 (desde ene-26)
  ext       = "https://w6.seg-social.es/PXWeb/sq/77a80e0a-606a-41c1-90a8-8a1c2bbf44d6",  # extranjeros: sexo, régimen y UE/no UE
  ext_sec09 = "https://w6.seg-social.es/PXWeb/sq/616a5487-f3c2-4f9e-9814-f5009d0a4330",  # extranjeros por sección CNAE-2009
  ext_sec25 = "https://w6.seg-social.es/PXWeb/sq/362ed329-6e07-4782-b53e-a54fa14eb94e"   # extranjeros por sección CNAE-2025
)

# ── Seguridad Social: respaldo con los Excel mensuales ───────────────
# Solo se usan si PXWeb todavía no tiene el último mes. El enlace del Excel
# de cada año se busca solo en estas páginas.
paginas_ss_excel <- list(
  afiliacion  = "https://www.seg-social.es/wps/portal/wss/internet/EstadisticasPresupuestosEstudios/Estadisticas/EST8/EST10/EST290/EST291",
  extranjeros = "https://www.seg-social.es/wps/portal/wss/internet/EstadisticasPresupuestosEstudios/Estadisticas/EST8/EST10/EST290/EST292"
)
# Altas y bajas por regímenes, CC.AA. y provincias (un Excel por año; los enlaces se leen de esta página)
pagina_ss_altas_bajas <- "https://www.seg-social.es/wps/portal/wss/internet/EstadisticasPresupuestosEstudios/Estadisticas/EST8/EST11/2851"
# Pestañas de los Excel (las mismas desde 2025)
hojas_ss_excel <- list(regimen = "Tabla_3_6", actividad = "Tabla_4_ABC", contrato = "Tabla_9",
                       ext_sexo = "Tabla 1", ext_act = "Tabla 2")

# ── SEPE: ficheros de avance mensuales ───────────────────────────────
# Mes desde el que se descarga el paro registrado (la afiliación de PXWeb
# también empieza en 2012). La dirección se construye con la fecha.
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
version_cache <- "v7"
