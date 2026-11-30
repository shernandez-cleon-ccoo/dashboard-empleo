#!/usr/bin/env bash
# Comprobación rápida (sin R): ¿falta el último mes y el SEPE ya lo ha publicado?
# Escribe "actualizar=true|false" en $GITHUB_OUTPUT.
set -uo pipefail

esperado=$(date -u -d "$(date -u +%Y-%m-01) -1 month" +%Y-%m)
ultimo=$(cat data/ultimo_mes.txt 2>/dev/null || echo "ninguno")
echo "Último mes en el repositorio: $ultimo · mes esperado: $esperado"

decidir() { echo "actualizar=$1" >> "${GITHUB_OUTPUT:-/dev/stdout}"; exit 0; }

[ "${FORZAR:-false}" = "true" ] && { echo "Ejecución forzada a mano."; decidir true; }
[ ! -f data/panel.rds ] && { echo "No hay panel: carga inicial completa."; decidir true; }
[[ "$ultimo" > "$esperado" || "$ultimo" == "$esperado" ]] && { echo "Datos al día."; decidir false; }

anio=${esperado:0:4}; mes=${esperado:5:2}
url="https://www.sepe.es/SiteSepe/contenidos/que_es_el_sepe/estadisticas/datos_avance/datos/datos_${anio}/Av_sispe_${anio:2:2}${mes}.xls"
cabecera=$(curl -sk --max-time 60 -A "Mozilla/5.0" "$url" | head -c 4 | od -An -tx1 | tr -d ' \n')
if [ "$cabecera" = "d0cf11e0" ]; then
  echo "El SEPE ya ha publicado $esperado: se actualiza."
  decidir true
fi
echo "El SEPE todavía no ha publicado $esperado."
decidir false
