# Sitio web de difusión — Barómetro Regional Magallanes 2024

Sitio estático (Quarto + `echarts4r`) con los resultados del informe general del
Barómetro. Sigue el modelo del sitio [EBD Magallanes 2025](https://uer-umag.github.io/ebd-magallanes-2025/):
una página por módulo y un bloque por pregunta con pestañas Total / Sexo / Edad /
GSE / Territorio, tabla desplegable y comentario.

Publicado en <https://uer-umag.github.io/barometro-magallanes-2024/>

## Generar y publicar

```bash
./sitio.sh render      # genera _site/
./sitio.sh publicar    # genera y publica en la rama gh-pages
```

Usar siempre `sitio.sh`: Quarto no encuentra los archivos en una ruta con
corchetes («[Encuesta] Barómetro…»), y el script trabaja en una copia temporal.
Las fuentes van en `main`. El repositorio git vive fuera de Google Drive
(`~/git/barometro-magallanes-2024.git`).

## Cifras

La base de datos **no se publica**. El sitio se genera localmente con
`Informes/Informe_General_2024/R/setup_datos.R`, el mismo código del informe
impreso; si cambia ahí el ponderador, cambian ambos. Los textos son los del
`.Rnw`: una corrección al informe debe repetirse en el `.qmd` correspondiente.

| Archivo | Contenido |
|---|---|
| `_quarto.yml`, `estilos.scss` | Navegación y estilos (Asap; petróleo, aguamarina y coral) |
| `R/setup_web.R` | Gráficos y bloques: `bloque()`, `bateria()`, `notas()`, `multiple()` |
| `js/tabs.html` | Pestañas, alto de los gráficos y crédito sobre la foto |
| `descargas/` | Informe en PDF (lo copia `compilar.sh` del informe) |

Fotografías: Repositorio de Imágenes SERNATUR Magallanes.
