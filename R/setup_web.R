###########################################################################
# Setup del sitio web de difusión — Barómetro Regional Magallanes 2024
# descripción:
#   Gráficos echarts (echarts4r) y bloques de pregunta para el sitio Quarto.
#   Los datos y las estimaciones vienen de setup_datos.R del informe impreso
#   (única fuente de cifras). Adaptado del sitio EBD Magallanes 2025.
#   La base de datos no se publica: el sitio se renderiza localmente.
# fecha creación: 2026-12-28
###########################################################################

suppressPackageStartupMessages({
  library(htmltools)
  library(echarts4r)
})

# Datos y estimaciones: tab_pct(), media(), fila_pct(), fila_media(), P_num(), M()
# (sitio.sh entrega la ruta del informe en DIR_INFORME)
DIR_INFORME <- Sys.getenv("DIR_INFORME", "../Informes/Informe_General_2024")
local({
  aqui <- setwd(DIR_INFORME); on.exit(setwd(aqui))
  source("R/setup_datos.R", local = globalenv())
})
P <- function(...) pct(P_num(...))

# Constantes y comprobaciones del informe -------------------------------------------
moe    <- 100 * 1.96 * sqrt(0.25 / N_TOTAL)
n_pres <- sum(br$modalidad == "Presencial")
n_tel  <- sum(br$modalidad == "Telefónica")

RM <- "Prov. Magallanes"; RR <- "Resto de la región"
AFEC   <- "Sí, me he sentido afectado"
APORTA <- c("Aporta algo", "Aporta mucho")
MAS    <- "Habrá más oportunidades"
MENOS  <- "Habrá menos oportunidades"
CONFIAR <- "Se puede confiar en las personas"
NAC <- "Autoridades nacionales"; REG <- "Autoridades regionales"; COM <- "Autoridades comunales"
CENTRAL <- levels(br$G2)[1]; AUTON <- levels(br$G2)[2]
DEMO <- levels(br$H1)[1]; AUTOR <- levels(br$H1)[2]; LOMISMO <- levels(br$H1)[3]
IGUAL <- "El Estado y las familias por igual"; FAMILIAS <- "Solo las familias"
LOCAL <- c("Su barrio", "Su pueblo o localidad", "Su comuna", "Su ciudad", "Su región")
REDES <- levels(br$E2)[7]
tema <- function(x) names(TEMAS)[TEMAS == x]
vent <- function(x) names(VENTAJAS)[VENTAJAS == x]
stopifnot(  # afirmaciones de «Resultados principales»
  P_num("A1", "Su región") == max(tab_pct("A1")$pct),
  P_num("E1_7", "Sí") == max(map_dbl(paste0("E1_", 1:7), \(v) P_num(v, "Sí"))),
  P_num(tema("Salud"), "Sí") == max(map_dbl(names(TEMAS), \(v) P_num(v, "Sí"))),
  media("B3_3") == min(map_dbl(grep("^B[34]_[0-9]+$", names(br), value = TRUE), \(v) media(v))),
  P_num("F4_8", APORTA) == max(map_dbl(grep("^F4_[0-9]+$", names(br), value = TRUE), \(v) P_num(v, APORTA))),
  P_num("I1_2", MAS) == max(map_dbl(grep("^I1_[0-9]+$", names(br), value = TRUE), \(v) P_num(v, MAS))),
  P_num(vent("Sus riquezas naturales"), "Sí") == max(map_dbl(names(VENTAJAS), \(v) P_num(v, "Sí"))))

# Paleta (la del informe impreso) ---------------------------------------------------
VIOLETA   <- "#593d80"
SERIE     <- "#2a718a"
AGUA      <- "#6fc3ac"
GRIS_NSNR <- "#cfccd8"
GRIS_CAT  <- "#c9c8d2"
DIV_NEG2  <- c("#d9574a", "#f0b5ad")
DIV_POS2  <- c("#93bfce", "#205c7e")
DIV_NEUTR <- "#dfdee6"
# Grupos nominales (sexo, territorio): se distinguen también por luminosidad
PAL_NOMINAL <- c("#35a386", "#593d80")
# Grupos ordenados (edad, GSE): rampa petróleo de un solo tono
PAL_ORDINAL <- list(`3` = c("#93bfce", "#3f86a0", "#17465f"),
                    `4` = c("#a9cddb", "#6aa3b9", "#2f7a95", "#17465f"))

colores_grupo <- function(var, grupos) {
  k <- length(grupos)
  if (var %in% c("edad", "gse")) PAL_ORDINAL[[as.character(k)]] else PAL_NOMINAL[seq_len(k)]
}
colores_escala <- function(niveles, n_neg, neutral = NULL) {
  n_pos <- length(niveles) - n_neg - length(neutral)
  neg <- if (n_neg == 1) DIV_NEG2[1] else DIV_NEG2[seq_len(n_neg)]
  pos <- if (n_pos == 1) DIV_POS2[2] else DIV_POS2[seq_len(n_pos)]
  setNames(c(neg, if (!is.null(neutral)) DIV_NEUTR, pos), niveles)
}
color_texto <- function(f) ifelse(f %in% c(DIV_NEG2[1], DIV_POS2[2], VIOLETA, SERIE), "#ffffff", "#0e1021")

ordenar_total <- function(t, orden) {
  t <- t |> filter(pct > 0 | cat != "NS/NR") |>
    mutate(cola = case_when(cat == "NS/NR" ~ 2, orden == "frecuencia" & str_detect(cat, "^Otr[oa]") ~ 1, .default = 0))
  switch(orden,
    frecuencia = arrange(t, cola, desc(pct)),
    escala     = arrange(t, cola, desc(as.integer(cat))),
    fijo       = arrange(t, cola, as.integer(cat)))
}

# Los valores se redondean una sola vez, aquí a 1 decimal como en num(): con 2 decimales
# el navegador volvería a redondear (44,948 → 44,95 → 45,0).
# Gráficos echarts ---------------------------------------------------------------

# Entre comillas: un nombre de familia que contiene un número ("3") sin
# comillas invalida la declaración de fuente del canvas y echarts cae a 10px
FUENTE <- "'Asap', system-ui, sans-serif"

js_pct <- "function(v){return (Math.round(v*10)/10).toFixed(1).replace('.', ',');}"

tooltip_base <- list(
  backgroundColor = "#ffffff", borderColor = "#d6d3de", borderWidth = 1,
  padding = c(8, 12), textStyle = list(color = "#0e1021", fontFamily = FUENTE, fontSize = 13),
  extraCssText = "box-shadow:0 6px 18px rgba(14,16,33,.16);border-radius:2px;border-top:3px solid #e56356;"
)

opt_base <- function() {
  list(
    textStyle = list(fontFamily = FUENTE, color = "#1c1b2b"),
    animationDuration = 500
  )
}

eje_categorias <- function(cats, ancho = 34) {
  list(
    type = "category", data = as.list(str_wrap(cats, ancho)), inverse = TRUE,
    axisTick = list(show = FALSE),
    axisLine = list(show = FALSE),
    axisLabel = list(color = "#0e1021", fontSize = 14, lineHeight = 17, margin = 12, interval = 0)
  )
}

eje_valor_oculto <- function(max = NULL) {
  c(list(type = "value", show = FALSE), if (!is.null(max)) list(max = max))
}

eje_pct_visible <- function() {
  list(
    type = "value", max = 100,
    axisLabel = list(formatter = "{value}%", color = "#625f70"),
    splitLine = list(lineStyle = list(color = "#eae8ee"))
  )
}

# Celular -------------------------------------------------------------------
# En contenedores angostos el nombre de cada categoría va SOBRE su barra
# (la barra usa todo el ancho) y la leyenda se envuelve completa. Se usa el
# mecanismo `media` de echarts; el alto del contenedor lo ajusta js/tabs.html
# leyendo data-alto / data-alto-movil.
ANCHO_MOVIL <- 560

# Etiquetas largas: hasta varias líneas de ~46 caracteres sobre la barra
envolver_movil <- function(cats) str_wrap(cats, 46)
lineas_extra <- function(cats) max(str_count(envolver_movil(cats), "\n"))

eje_movil <- function(cats, pad) {
  list(
    data = as.list(envolver_movil(cats)),
    axisLabel = list(
      inside = TRUE, verticalAlign = "bottom", align = "left",
      padding = c(0, 0, pad, 0), margin = 0,
      fontSize = 12.5, lineHeight = 15, width = 330, overflow = "break"
    )
  )
}

# Alto aproximado de una leyenda envuelta en ~330 px de ancho
alto_leyenda <- function(nombres, ancho = 330) {
  w <- 12 + 5 + nchar(nombres) * 6.6 + 12
  lineas <- 1; usado <- 0
  for (x in w) {
    if (usado + x > ancho && usado > 0) { lineas <- lineas + 1; usado <- 0 }
    usado <- usado + x
  }
  lineas * 19 + 6
}

ec <- function(opt, alto, movil = NULL, alto_movil = NULL) {
  o <- if (is.null(movil)) opt else
    list(baseOption = opt,
         media = list(list(query = list(maxWidth = ANCHO_MOVIL), option = movil)))
  w <- e_charts(width = "100%", height = alto) |> e_list(o)
  if (is.null(alto_movil)) return(w)
  div(class = "ec-wrap", `data-alto` = alto, `data-alto-movil` = round(alto_movil), w)
}

#' Barras horizontales, una serie (panel Total)
graf_barras <- function(t, colores = NULL, orden = "frecuencia") {
  t <- ordenar_total(t, orden)
  cats <- as.character(t$cat)
  fill <- if (is.null(colores)) rep(SERIE, length(cats)) else unname(colores[cats])
  fill[is.na(fill)] <- SERIE
  fill[cats == "NS/NR"] <- GRIS_NSNR
  datos <- map2(t$pct, fill, function(v, f) {
    list(value = round(v, 1), itemStyle = list(color = f))
  })
  opt <- c(opt_base(), list(
    grid = list(left = 8, right = 64, top = 6, bottom = 6, containLabel = TRUE),
    xAxis = eje_valor_oculto(),
    yAxis = eje_categorias(cats),
    tooltip = c(tooltip_base, list(
      trigger = "item",
      formatter = htmlwidgets::JS(paste0(
        "function(p){var f=", js_pct, ";return '<b>'+p.name.replace(/\\n/g,' ')+'</b><br>'+f(p.value)+",
        "'%';}"
      ))
    )),
    series = list(list(
      type = "bar", data = datos, barMaxWidth = 22, barCategoryGap = "28%",
      itemStyle = list(borderRadius = c(0, 4, 4, 0)),
      label = list(
        show = TRUE, position = "right", color = "#0e1021", fontWeight = "bold",
        fontSize = 13,
        formatter = htmlwidgets::JS(paste0("function(p){var f=", js_pct, ";return f(p.value)+'%';}"))
      ),
      emphasis = list(itemStyle = list(opacity = 0.85))
    ))
  ))
  # Alto por fila según las líneas de su etiqueta (etiquetas de 3 líneas
  # se encimaban con un alto fijo de 32 px)
  lineas <- str_count(str_wrap(cats, 34), "\n") + 1
  alto <- 14 + sum(pmax(32, 19 * lineas + 16))
  movil <- list(
    grid = list(left = 0, right = 52, top = 4 + 8 * lineas_extra(cats), bottom = 4, containLabel = FALSE),
    yAxis = eje_movil(cats, pad = 11),
    series = list(list(barMaxWidth = 14))
  )
  ec(opt, max(alto, 100), movil, 10 + 8 * lineas_extra(cats) + (46 + 15 * lineas_extra(cats)) * length(cats))
}

#' Barras apiladas al 100% (una barra por fila). NS/NR fuera del gráfico,
#' dentro del denominador (convención del proyecto).
#' `t` necesita columnas: fila, cat, pct
graf_apilado <- function(t, niveles, colores, ancho_eje = 30, leyenda = TRUE) {
  filas <- levels(t$fila)
  series <- map(niveles, function(nv) {
    sub <- t |> filter(cat == nv)
    vals <- map(filas, function(f) {
      r <- sub |> filter(fila == f)
      if (nrow(r) == 0) list(value = 0) else list(value = round(r$pct, 1))
    })
    list(
      name = nv, type = "bar", stack = "total", data = vals, barMaxWidth = 26,
      itemStyle = list(color = unname(colores[nv]), borderColor = "#ffffff", borderWidth = 2),
      label = list(
        show = TRUE, position = "inside", color = color_texto(unname(colores[nv])),
        fontWeight = "bold", fontSize = 12,
        formatter = htmlwidgets::JS(paste0(
          "function(p){var f=", js_pct, ";return p.value>=3?f(p.value):'';}"
        ))
      ),
      # La etiqueta solo se muestra si cabe dentro del segmento (en móvil
      # los segmentos son angostos y las cifras chocaban entre sí)
      labelLayout = htmlwidgets::JS(
        "function(p){return (p.labelRect.width + 6 > p.rect.width) ? {fontSize: 0.01} : {hideOverlap: true};}"
      ),
      emphasis = list(focus = "series")
    )
  })
  opt <- c(opt_base(), list(
    legend = if (leyenda) list(
      top = 0, left = 0, itemWidth = 12, itemHeight = 12, icon = "roundRect",
      textStyle = list(fontSize = 12.5, color = "#1c1b2b")
    ) else list(show = FALSE),
    grid = list(left = 8, right = 16, top = if (leyenda) alto_leyenda(niveles, 780) + 15 else 6, bottom = 6, containLabel = TRUE),
    xAxis = eje_valor_oculto(100),
    yAxis = eje_categorias(filas, ancho_eje),
    tooltip = c(tooltip_base, list(
      trigger = "item",
      formatter = htmlwidgets::JS(paste0(
        "function(p){var f=", js_pct, ";return '<b>'+p.name.replace(/\\n/g,' ')+'</b><br>'+",
        "p.marker+p.seriesName+': <b>'+f(p.value)+'%</b>';}"
      ))
    )),
    series = series
  ))
  n_lineas <- sum(str_count(str_wrap(filas, ancho_eje), "\n"))
  alto <- (if (leyenda) alto_leyenda(niveles, 780) + 25 else 14) + 40 * length(filas) + 10 * n_lineas
  h_ley <- if (leyenda) alto_leyenda(niveles) else 0
  movil <- list(
    legend = list(type = "plain"),
    grid = list(left = 0, right = 2, top = h_ley + 22 + 8 * lineas_extra(filas), bottom = 4, containLabel = FALSE),
    yAxis = eje_movil(filas, pad = 14),
    series = map(niveles, ~ list(barMaxWidth = 18))
  )
  ec(opt, alto, movil, h_ley + 26 + 8 * lineas_extra(filas) + (50 + 15 * lineas_extra(filas)) * length(filas))
}

#' Barras horizontales agrupadas: una serie por grupo del cruce
graf_agrupado <- function(t, filas, grupos, colores, sufijo = "%", max = NULL,
                          colores_fila = NULL) {
  js_num <- js_pct
  una_serie <- length(grupos) == 1
  series <- map2(grupos, colores, function(g, col) {
    sub <- t |> filter(grupo == g)
    vals <- map(filas, function(f) {
      r <- sub |> filter(fila == f)
      if (nrow(r) == 0) list(value = 0) else list(value = round(r$valor, 1))
    })
    if (!is.null(colores_fila)) {
      vals <- map2(vals, colores_fila, function(v, cf) c(v, list(itemStyle = list(color = cf))))
    }
    list(
      name = g, type = "bar", data = vals,
      barMaxWidth = if (una_serie) 20 else 14, barGap = "15%",
      itemStyle = list(color = col, borderRadius = c(0, 3, 3, 0)),
      label = list(
        show = TRUE, position = "right", fontSize = if (una_serie) 13 else 11,
        fontWeight = if (una_serie) "bold" else "normal",
        color = if (una_serie) "#0e1021" else "#454354", distance = 4,
        formatter = htmlwidgets::JS(paste0("function(p){var f=", js_num, ";return f(p.value);}"))
      ),
      emphasis = list(focus = "series")
    )
  })
  opt <- c(opt_base(), list(
    legend = if (una_serie) list(show = FALSE) else
      list(top = 0, left = 0, itemWidth = 12, itemHeight = 12, icon = "roundRect",
           textStyle = list(fontSize = 12.5, color = "#1c1b2b")),
    grid = list(left = 8, right = 40, top = if (una_serie) 8 else 36, bottom = 8, containLabel = TRUE),
    xAxis = c(list(
      type = "value",
      axisLabel = list(formatter = paste0("{value}", sufijo), color = "#625f70"),
      splitLine = list(lineStyle = list(color = "#eae8ee"))
    ), if (!is.null(max)) list(max = max)),
    yAxis = eje_categorias(filas),
    tooltip = c(tooltip_base, list(
      trigger = "axis", axisPointer = list(type = "shadow", shadowStyle = list(color = "rgba(32,92,126,.07)")),
      formatter = htmlwidgets::JS(paste0(
        "function(ps){var f=", js_num, ";var s='<b>'+ps[0].name.replace(/\\n/g,' ')+'</b>';",
        "ps.forEach(function(p){s+='<br>'+p.marker+p.seriesName+': <b>'+f(p.value)+'", sufijo,
        "</b>';});return s;}"
      ))
    )),
    series = series
  ))
  n_lineas <- sum(str_count(str_wrap(filas, 34), "\n"))
  alto <- 48 + length(filas) * (length(grupos) * 13 + 22) + 6 * n_lineas
  k <- length(grupos)
  h_ley <- if (una_serie) 0 else alto_leyenda(grupos)
  movil <- list(
    grid = list(left = 0, right = 40, top = (if (una_serie) 22 else h_ley + 20) + 8 * lineas_extra(filas),
                bottom = 26, containLabel = FALSE),
    yAxis = eje_movil(filas, pad = round(k * 6.5 + 6)),
    series = map(grupos, ~ list(barMaxWidth = 12))
  )
  ec(opt, max(alto, 160), movil, h_ley + 52 + 8 * lineas_extra(filas) + length(filas) * (k * 13 + 40 + 15 * lineas_extra(filas)))
}

# Tablas por grupo ----------------------------------------------------------------
# Las mismas cifras que la tabla «por grupo» del informe impreso, en un
# desplegable bajo el gráfico.
COLS <- columnas_cruce()
COL_TOTAL <- COLS[1, ]
filas_a_matriz <- function(filas) do.call(rbind, filas)

#' «Por sexo, edad, GSE y territorio»
etiqueta_cruces <- function(cruzar) {
  nombres <- unname(cruces[cruzar])
  nombres <- ifelse(nombres == "GSE", nombres, tolower(nombres))
  if (length(nombres) > 1) {
    nombres <- c(paste(head(nombres, -1), collapse = ", "), tail(nombres, 1))
  }
  paste("Por", paste(nombres, collapse = " y "))
}

#' Tabla desplegable bajo el gráfico. `etiquetas`: nombre de cada fila de
#' `valores`; las filas NS/NR van en gris itálica, como en el informe.
tabla_desplegable <- function(etiquetas, valores, cols, texto = NULL, nota = NULL) {
  hay_cruces <- any(cols$cruce != "total")
  es_total <- cols$cruce == "total"
  bloques <- rle(cols$cruce[!es_total])
  # Primera columna de cada cruce: lleva un filete a la izquierda
  inicios <- which(cols$cruce != lag(cols$cruce, default = "") & !es_total)

  encabezado <- if (hay_cruces) {
    tags$thead(
      tags$tr(
        tags$td(rowspan = 2),
        tags$th(scope = "col", rowspan = 2, class = "tc-total", "Total"),
        map2(bloques$values, bloques$lengths, function(by, k) {
          tags$th(scope = "colgroup", colspan = k, class = "tc-cruce", cruces[[by]])
        })
      ),
      tags$tr(map(which(!es_total), function(j) {
        # Los encabezados van en una línea; solo los de territorio se parten
        nombre <- switch(cols$grupo[j],
          "Prov. Magallanes" = HTML("Prov.<br>Magall."),
          "Resto de la región" = HTML("Resto de<br>la región"),
          cols$grupo[j]
        )
        tags$th(scope = "col", class = if (j %in% inicios) "tc-inicio", nombre)
      }))
    )
  } else {
    tags$thead(tags$tr(tags$td(), tags$th(scope = "col", class = "tc-total", "Total")))
  }

  cuerpo <- tags$tbody(map(seq_along(etiquetas), function(r) {
    tags$tr(
      class = if (etiquetas[r] == "NS/NR") "tc-ns",
      tags$th(scope = "row", etiquetas[r]),
      map(seq_len(nrow(cols)), function(j) {
        clase <- c(if (es_total[j]) "tc-total", if (j %in% inicios) "tc-inicio")
        tags$td(class = if (length(clase)) paste(clase, collapse = " "), num(valores[r, j]))
      })
    )
  }))

  tags$details(
    class = "q-tabla",
    tags$summary(tags$span(class = "q-tabla-ver", "Ver tabla"),
                 tags$span(class = "q-tabla-ocultar", "Ocultar tabla")),
    if (hay_cruces) tags$p(class = "q-tabla-etiqueta", etiqueta_cruces(setdiff(unique(cols$cruce), "total"))),
    div(
      class = "q-tabla-scroll", tabindex = "0",
      tags$table(class = paste("tabla-cruce", if (!hay_cruces) "tc-simple"),
                 `aria-label` = texto, encabezado, cuerpo)
    ),
    if (!is.null(nota)) tags$p(class = "q-tabla-nota", HTML(nota))
  )
}

# Bloques de pregunta ------------------------------------------------------------

#' Contenedor con pestañas (Total / Sexo / Edad / GSE / Territorio). Sin línea
#' de fuente: en el sitio es redundante (sí la lleva el informe impreso).
bloque_tabs <- function(id, paneles, texto = NULL, tabla = NULL) {
  botones <- imap(paneles, function(pn, i) {
    tags$button(
      class = paste("q-tab", if (i == 1) "activo"), type = "button", role = "tab",
      `aria-selected` = if (i == 1) "true" else "false",
      `data-panel` = paste0(id, "-", i), pn$titulo
    )
  })
  cuerpos <- imap(paneles, function(pn, i) {
    div(
      class = paste("q-panel", if (i == 1) "activo"), id = paste0(id, "-", i), role = "tabpanel",
      if (!is.null(pn$nota)) tags$p(class = "q-nota", HTML(pn$nota)),
      pn$grafico,
      if (!is.null(pn$pie)) div(class = "q-pie", HTML(pn$pie))
    )
  })
  div(
    class = "q-bloque", id = paste0("q-", id),
    if (!is.null(texto)) tags$p(class = "q-texto", tags$b("P:"), " ", texto),
    if (length(paneles) > 1) div(class = "q-tabs", role = "tablist", `aria-label` = "Desagregación", botones),
    div(class = "q-paneles", cuerpos),
    tabla
  )
}

#' Pie de panel: partes no vacías como <span>. El n no se muestra (va una
#' sola vez en Participantes) ni se informa significación (decisión del
#' 2026-10-14, igual que el informe impreso).
pie_base <- function(...) {
  partes <- c(...)
  if (length(partes)) paste0("<span>", partes, "</span>", collapse = "") else NULL
}

#' Un panel por cruce con barras agrupadas. `valor(item, by)` devuelve las
#' cifras de una fila por grupo.
paneles_cruce <- function(filas, valor, nota = NULL, sufijo = "%", max = NULL) {
  map(names(cruces), function(by) {
    grupos <- levels(br[[by]])
    t <- map_dfr(names(filas), \(v) tibble::tibble(fila = filas[[v]], grupo = grupos, valor = as.vector(valor(v, by))))
    list(titulo = cruces[[by]], nota = nota,
         grafico = graf_agrupado(t, unname(filas), grupos, colores_grupo(by, grupos), sufijo, max))
  })
}
pct_grupo <- function(var, cats, by) {
  t <- tab_pct(var, by); s <- t[t$cat %in% cats, ]
  as.vector(tapply(s$pct, s$grupo, sum))
}

#' Pregunta de respuesta única. orden: "frecuencia", "fijo" o "escala".
#' Con n_neg, colores divergentes y cruces en barras apiladas.
#' cruzar = FALSE: solo el total (preguntas con filtro y perfil).
bloque <- function(var, texto = NULL, orden = "frecuencia", n_neg = NULL, neutral = NULL,
                   cruzar = TRUE, nota = NULL) {
  t0 <- tab_pct(var)
  niveles <- setdiff(levels(t0$cat), "NS/NR")
  colores <- if (!is.null(n_neg)) colores_escala(niveles, n_neg, neutral)
  paneles <- list(list(titulo = "Total", grafico = graf_barras(t0, colores, orden), pie = nota))
  filas <- as.character(ordenar_total(t0, orden)$cat)
  if (cruzar) {
    if (!is.null(n_neg)) {
      paneles <- c(paneles, map(names(cruces), function(by) {
        t <- bind_rows(mutate(t0, grupo = "Total"), mutate(tab_pct(var, by), grupo = as.character(grupo))) |>
          mutate(fila = factor(grupo, c("Total", levels(br[[by]]))))
        list(titulo = cruces[[by]], grafico = graf_apilado(t, niveles, colores), pie = "<span>NS/NR no se grafica</span>")
      }))
    } else {
      f <- setdiff(filas, "NS/NR")
      paneles <- c(paneles, paneles_cruce(setNames(as.list(f), f), \(v, by) pct_grupo(var, v, by)))
    }
  }
  valores <- if (cruzar) map(filas, \(f) fila_pct(var, f)) else map(filas, \(f) P_num(var, f))
  bloque_tabs(var, paneles, texto,
              tabla_desplegable(filas, filas_a_matriz(valores), if (cruzar) COLS else COL_TOTAL, texto))
}

#' Batería con una misma escala; los cruces muestran el % de `favorables`
bateria <- function(id, items, colores, favorables, etiqueta_fav, texto) {
  items <- items[order(-map_dbl(names(items), \(v) P_num(v, favorables)))]
  t <- map_dfr(names(items), \(v) mutate(tab_pct(v), cat = as.character(cat), fila = items[[v]])) |>
    mutate(fila = factor(fila, levels = unname(items)))
  nota <- paste0("Porcentaje que responde <b>«", etiqueta_fav, "»</b>.")
  paneles <- c(
    list(list(titulo = "Total", grafico = graf_apilado(t, names(colores), colores, ancho_eje = 34),
              pie = paste0("<span>Ítems ordenados por «", str_to_lower(etiqueta_fav), "»</span><span>NS/NR no se grafica</span>"))),
    paneles_cruce(as.list(items), \(v, by) pct_grupo(v, favorables, by), nota, max = 100))
  bloque_tabs(id, paneles, texto, tabla_desplegable(
    unname(items), filas_a_matriz(map(names(items), \(v) fila_pct(v, favorables))), COLS, texto,
    paste0("La tabla muestra el porcentaje que responde «", etiqueta_fav, "».")))
}

#' Batería de notas 1–7: total por tramos de nota; cruces y tabla con promedios
notas <- function(id, items, texto) {
  items <- items[order(-map_dbl(names(items), \(v) media(v)))]
  t <- map_dfr(names(items), \(v) mutate(tab_pct(paste0(v, "_t")), cat = as.character(cat), fila = items[[v]])) |>
    mutate(fila = factor(fila, levels = unname(items)))
  paneles <- c(
    list(list(titulo = "Total",
              grafico = graf_apilado(t, NOTAS, setNames(c(DIV_NEG2[1], DIV_NEUTR, DIV_POS2[2]), NOTAS), ancho_eje = 34),
              pie = "<span>Porcentaje por tramo de nota</span><span>Ítems ordenados por nota promedio</span><span>NS/NR no se grafica</span>")),
    paneles_cruce(as.list(items), \(v, by) media(v, by),
                  "Nota promedio en la escala de 1 a 7; excluye NS/NR.", sufijo = "", max = 7))
  bloque_tabs(id, paneles, texto, tabla_desplegable(
    unname(items), filas_a_matriz(map(names(items), fila_media)), COLS, texto,
    "La tabla muestra la nota promedio (escala de 1 a 7); excluye NS/NR."))
}

#' Conjunto de ítems dicotómicos: % que responde `si`, de mayor a menor
multiple <- function(id, items, texto, si = "Sí", nota, top = NULL) {
  v <- map_dbl(names(items), \(x) P_num(x, si))
  items <- items[order(-v)]; v <- sort(v, decreasing = TRUE)
  if (!is.null(top)) { items <- head(items, top); v <- head(v, top) }
  t0 <- tibble::tibble(cat = factor(unname(items), levels = unname(items)), pct = v)
  paneles <- c(list(list(titulo = "Total", grafico = graf_barras(t0, orden = "fijo"), pie = nota)),
               paneles_cruce(as.list(items), \(x, by) pct_grupo(x, si, by), nota))
  bloque_tabs(id, paneles, texto, tabla_desplegable(
    unname(items), filas_a_matriz(map(names(items), \(x) fila_pct(x, si))), COLS, texto))
}

#' Entrevistas sin ponderar por grupo de análisis (única mención del n por grupo)
tabla_n <- function() {
  filas <- c(list(tags$tr(tags$th(scope = "row", "Total"), tags$td(tags$b(num(N_TOTAL, 0))))),
    unlist(imap(cruces, function(nombre, by) {
      n <- table(br[[by]])
      imap(names(n), \(g, i) tags$tr(
        tags$th(scope = "row", if (i == 1) tags$span(class = "tabla-n-cruce", nombre), g),
        tags$td(num(n[[g]], 0))))
    }), recursive = FALSE))
  div(class = "q-bloque",
    tags$p(class = "q-texto", tags$b("Entrevistas por grupo de análisis"), " (número sin ponderar)"),
    tags$table(class = "tabla-n",
      tags$thead(tags$tr(tags$th(scope = "col", "Grupo"), tags$th(scope = "col", "Entrevistas"))),
      tags$tbody(filas)))
}

# Aperturas -------------------------------------------------------------------------
#' «Resultados principales»: pares cifra, texto
principales <- function(...) {
  tags$section(class = "principales", `aria-label` = "Resultados principales",
    tags$p(class = "principales-rotulo", "Resultados principales"),
    tags$dl(map(list(...), \(x) div(class = "principal-fila", tags$dt(x[1]), tags$dd(x[2])))))
}
#' Lugar y coordenadas de la foto de apertura (js/tabs.html lo ubica sobre la foto)
credito_foto <- function(lugar, coord) {
  tags$p(class = "credito-foto", tags$b(lugar), " ", tags$span(class = "coord", coord), " ",
         tags$span("Foto: SERNATUR Magallanes"))
}
