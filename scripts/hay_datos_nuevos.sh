#!/usr/bin/env bash
# Comprobación rápida (sin R) de si hay datos nuevos que descargar.
# Cada serie se publica en una fecha distinta:
#   · paro y afiliación: 2.º-3.er día laborable del mes
#   · afiliación extranjera: hacia mitad de mes
# Escribe "actualizar=true|false" en $GITHUB_OUTPUT.
set -uo pipefail

esperado=$(date -u -d "$(date -u +%Y-%m-01) -1 month" +%Y-%m)
dia=$(date -u +%-d)
mes_de() { grep -E "^$1=" data/ultimos_meses.txt 2>/dev/null | cut -d= -f2 || true; }
af=$(mes_de afiliacion); pa=$(mes_de paro); ex=$(mes_de afil_extranjera)
echo "Mes esperado: $esperado · afiliación: ${af:-?} · paro: ${pa:-?} · afiliación extranjera: ${ex:-?}"

decidir() { echo "actualizar=$1" >> "${GITHUB_OUTPUT:-/dev/stdout}"; exit 0; }
atrasado() { [ -z "$1" ] || [[ "$1" < "$esperado" ]]; }

[ "${FORZAR:-false}" = "true" ] && { echo "Ejecución forzada a mano."; decidir true; }
[ ! -f data/panel.rds ] && { echo "No hay panel: carga inicial completa."; decidir true; }

# 1) Paro y afiliación: se mira si el SEPE ya ha publicado el fichero del mes
if atrasado "$af" || atrasado "$pa"; then
  anio=${esperado:0:4}; mes=${esperado:5:2}
  url="https://www.sepe.es/SiteSepe/contenidos/que_es_el_sepe/estadisticas/datos_avance/datos/datos_${anio}/Av_sispe_${anio:2:2}${mes}.xls"
  cabecera=$(curl -sk --max-time 60 -A "Mozilla/5.0" "$url" | head -c 4 | od -An -tx1 | tr -d ' \n')
  if [ "$cabecera" = "d0cf11e0" ]; then echo "El SEPE ya ha publicado $esperado: se actualiza."; decidir true; fi
  echo "El SEPE todavía no ha publicado $esperado."
  decidir false
fi

# 1b) El último mes salió del Excel de respaldo porque PXWeb aún no lo tenía:
#     se reintenta (días 2 a 20) para rehacerlo con PXWeb (que trae además edad, jornada…)
pxa=$(mes_de pxweb_afiliacion); pxe=$(mes_de pxweb_extranjera)
if [ "$dia" -ge 2 ] && [ "$dia" -le 20 ]; then
  if [ -n "$pxa" ] && atrasado "$pxa"; then echo "PXWeb aún no tenía la afiliación de $esperado: se reintenta."; decidir true; fi
  if [ -n "$pxe" ] && atrasado "$pxe" && ! atrasado "$ex"; then echo "PXWeb aún no tenía la afiliación extranjera de $esperado: se reintenta."; decidir true; fi
fi

# 2) Afiliación extranjera: a partir del día 10 se intenta hasta que aparezca
if atrasado "$ex" && [ "$dia" -ge 10 ]; then
  echo "Falta la afiliación extranjera de $esperado: se intenta."
  decidir true
fi

echo "Datos al día."
decidir false
