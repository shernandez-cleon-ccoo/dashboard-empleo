# Dashboard conjunto · Afiliación (TGSS) y paro registrado (SEPE)

## Estructura

```
dashboard_empleo/
├── app.R                 ← la app Shiny (solo lee data/panel.rds)
├── actualizar_datos.R    ← fuerza una actualización a mano
├── config_fuentes.R      ← consultas de la Seguridad Social y tablas del SEPE (no hay que tocarlo cada año)
├── R/
│   ├── territorios.R     ← tabla INE de provincias, alias de nombres y utilidades
│   ├── carga_pxweb.R     ← afiliación de la Seguridad Social (consultas de datos abiertos PXWeb)
│   ├── carga_ss_excel.R  ← respaldo: Excel de la Seguridad Social si PXWeb aún no tiene el mes
│   ├── carga_ss.R        ← utilidades de descarga con caché
│   ├── carga_sepe.R      ← lectura de los Av_sispe_AAMM.xls
│   ├── secciones.R       ← secciones CNAE-2009 y CNAE-2025 (nunca se comparan entre sí)
│   ├── panel.R           ← agregación, indicadores derivados y variaciones
│   ├── actualizacion.R   ← actualización automática (en segundo plano)
│   ├── utils_app.R       ← formato en castellano y gráficos
│   └── informe_pdf.R     ← informe PDF descargable (ggplot2 + grid, sin LaTeX)
├── scripts/generar_mapas.R ← regenera data/geo.rds con mapSpain (solo si cambian los contornos)
├── data/                 ← panel.rds (datos), geo.rds (mapas), logo.rds (logo del PDF)
├── data_raw/             ← caché: un .rds pequeño por fichero ya procesado
└── www/logo_ccoo.png     ← logo de la cabecera
```

Pestañas: Resumen, Afiliación total, Afiliación extranjera, Perfil del paro, Sectores, Contratación y Prestaciones.
«Territorio» admite España, cualquier comunidad o cualquier provincia. «Desglose» decide qué territorios salen en
mapas, rankings y dispersión, con opciones según el territorio: para una comunidad, «Provincias de …» (mapa ampliado
de la comunidad) o «Comunidades autónomas»; para una provincia, las de su comunidad o todas las de España; para España,
comunidades o provincias. «Comparar con» es «Sin comparación» por defecto. Cada pestaña tiene su mapa y su ranking con
un selector corto. Las variaciones se muestran sin selector: la mensual a la izquierda y la interanual a la derecha
(en el móvil, una debajo de otra); solo las secciones de actividad tienen selector de periodo y unidad. El botón «Descargar informe PDF»
de la cabecera genera un informe con el territorio, la comparación, el mes y el periodo elegidos.

## Primer uso

```r
install.packages(c("shiny", "shinydashboard", "plotly", "dplyr", "tidyr", "purrr",
                   "readxl", "httr", "lubridate", "stringi", "janitor", "ggplot2",
                   "callr", "rsconnect"))

setwd("ruta/a/dashboard_empleo")
shiny::runApp()   # si no hay datos, los descarga solo (la primera vez tarda unos minutos)
```

La primera ejecución lee ficheros reales que no he podido probar desde aquí. Revisa la consola:

- Si aparece `⚠ AAAA-MM: provincias incompletas en …`, la hoja del SEPE de ese mes tiene otra estructura (pasa a veces con ficheros antiguos). Ajusta `skip` en `config_fuentes.R`.
- Al final se imprime desde y hasta qué mes hay cada serie. Comprueba que afiliación y paro llegan al último mes publicado.

## Actualización automática (al ejecutar la app)

1. La app arranca al momento con lo que haya en `data/panel.rds`.
2. Si falta el último mes que ya debería estar publicado (p. ej. octubre cuando estamos en noviembre), lanza en segundo plano un proceso R aparte que:
   - comprueba primero si el SEPE ya ha publicado ese mes (si no, no descarga nada más);
   - si está publicado, baja los ficheros de la TGSS del año en curso y los meses nuevos del SEPE;
   - regenera `data/panel.rds`.
3. Mientras tanto aparece un aviso azul. Cuando termina, la app recarga los datos sola y salta al mes nuevo.

Si no hay `data/panel.rds` en absoluto, la primera vez lo descarga todo antes de arrancar (unos minutos).

Es el **respaldo** de GitHub: si al abrir la app (o cada 30 minutos con alguien conectado) falta el último mes
ya publicado, la app lo descarga en segundo plano y se recarga sola. Como mucho un intento cada media hora.
Lo descargado así se pierde cuando Connect Cloud reinicia la app; lo definitivo es lo que sube GitHub.
Se desactiva con la variable de entorno `AUTOACTUALIZAR=no`. Si no hay `data/panel.rds`, la descarga inicial se hace siempre.

No hay nada manual. La afiliación sale de consultas guardadas de datos abiertos de la Seguridad Social (PXWeb, catálogo e05072501 de datos.gob.es), que devuelven siempre la serie completa desde 2012 hasta el último mes publicado; el SEPE se descarga con una dirección que se construye a partir de la fecha. Solo habría que tocar `config_fuentes.R` si la Seguridad Social retira una consulta (la tarea de GitHub avisaría y la app seguiría con la última copia guardada) o si llega una nueva clasificación de actividades.

## Actualización en GitHub (GitHub Actions)

El flujo `.github/workflows/actualizar-datos.yml` mantiene los datos al día sin tu ordenador:

- Cada serie se publica en una fecha distinta y lleva su propio «último mes» (`data/ultimos_meses.txt`):
  - paro y afiliación, los primeros días laborables: los días 2 a 7 se comprueba siete veces;
  - afiliación extranjera, hacia mitad de mes: los días 10 a 20, dos veces al día;
  - el resto de días, una vez como red de seguridad. Los programados de GitHub a veces se retrasan o se saltan alguna ejecución; por eso hay varias, y nunca en punto.
- Cada ejecución mira primero, en segundos y sin instalar R (`scripts/hay_datos_nuevos.sh`), si falta el último mes y si el SEPE ya lo ha publicado. Si no, termina.
- Si hay datos nuevos: ejecuta `actualizar_datos.R`, regenera `manifest.json` y guarda en el repositorio `data/panel.rds`, `data/ultimo_mes.txt` y la caché `data_raw/`.
- Se puede lanzar a mano: pestaña **Actions → Actualizar datos → Run workflow** (con la opción «forzar» si quieres rehacerlo aunque parezca al día).

Si GitHub se retrasa, la app cubre el hueco: al arrancar busca ella misma el mes nuevo en segundo plano.

GitHub desactiva los programados de un repositorio público tras 60 días sin actividad. Como el flujo guarda datos cada mes, no debería pasar; si ocurre, se reactiva desde la pestaña Actions.

## Publicar en Posit Connect Cloud

1. Espera a que termine la primera ejecución del flujo (crea `data/panel.rds` y `manifest.json`).
2. En connect.posit.cloud: *Publish* → *Shiny* → repositorio `dashboard-empleo`, rama `main`, fichero principal `app.R`.
3. Activa la opción de volver a publicar automáticamente al hacer push (*Automatically publish on push*). Así cada actualización de datos llega sola a la app.

## Fuentes

- **Seguridad Social (PXWeb)**: afiliación media por sexo, provincia y régimen; por sección de actividad (una consulta para la CNAE-2009, hasta diciembre de 2025, y otra para la CNAE-2025, desde enero de 2026); afiliación extranjera por sexo, régimen y origen, y por sección; Régimen General por tipo de contrato y jornada; edad y sexo; Sistema Especial Agrario (activos e inactivos). Todo desde 2012.
- **SEPE**: ficheros de avance mensuales (paro registrado, contratos y prestaciones), desde 2012.

**Respaldo.** Si al publicarse los datos PXWeb aún no tiene el último mes, ese mes se toma de los ficheros Excel de la Seguridad Social, cuyo enlace se busca solo en su web (`R/carga_ss_excel.R`). Mientras tanto, GitHub sigue reintentando (días 2 a 20) y, cuando PXWeb se pone al día, el panel se rehace entero desde PXWeb, con edad, jornada y S.E. Agrario incluidos.

Al pasar a PXWeb se comprobó que las cifras coinciden con las de los ficheros anuales que se usaban antes (diferencias por redondeo, por debajo del 0,1 %).

## Indicadores

| Indicador | Cálculo |
|---|---|
| Temporalidad de la contratación | contratos temporales / contratos totales × 100 |
| Peso de la afiliación extranjera | afiliación extranjera / afiliación × 100 |
| Peso de la prestación contributiva | contributiva / total de personas beneficiarias × 100 |
| Saldo altas − bajas | suma de los regímenes |

Todo se calcula por provincia y se suma a comunidad autónoma y España. En tasas, las variaciones van en puntos.
