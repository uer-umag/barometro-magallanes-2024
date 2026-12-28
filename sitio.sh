#!/usr/bin/env bash
# Ejecuta Quarto en una copia temporal del sitio. Hace falta porque Quarto
# interpreta los corchetes de «[Encuesta] Barómetro…» como un patrón y no
# encuentra los archivos. El resultado se copia a _site/.
#   ./sitio.sh render      genera _site/
#   ./sitio.sh publicar    genera y publica en GitHub Pages (rama gh-pages)
set -euo pipefail
AQUI="$(cd "$(dirname "$0")" && pwd)"
COPIA="$(mktemp -d "${TMPDIR:-/tmp}/barometro2024_sitio.XXXXXX")"
export DIR_INFORME="$(cd "$AQUI/../Informes/Informe_General_2024" && pwd)"
rsync -a --exclude _site --exclude .quarto "$AQUI/" "$COPIA/"
cd "$COPIA"
case "${1:-render}" in
  render)   quarto render ;;
  publicar) quarto publish gh-pages --no-prompt --no-browser ;;
  *) echo "Uso: ./sitio.sh render | publicar"; exit 1 ;;
esac
rsync -a "$COPIA/_site/" "$AQUI/_site/"
