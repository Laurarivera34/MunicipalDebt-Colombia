# ESTADÍSTICAS DESCRIPTIVAS Y ANÁLISIS EXPLORATORIO

# LIMPIAR ENTORNO
rm(list = ls())

# PAQUETES
paquetes <- c(
  "tidyverse",
  "haven",
  "here",
  "skimr",
  "plotly",
  "osmdata",
  "sf",
  "leaflet",
  "gridExtra",
  "tmaptools",
  "geosphere",
  "tidymodels",
  "spatialsample",
  "knitr",
  "xfun",
  "kableExtra",
  "maps",       # Contorno de Colombia
  "scales",     # Etiquetas de porcentajes
  "gt",         # Tablas descriptivas
  "patchwork",
  "webshot2",   # Exportación de tablas a PNG
  "withr",      # Exportación de figuras
  "ggrepel"     # Etiquetas de la serie de desembolsos
)

paquetes_faltantes <- setdiff(paquetes, rownames(installed.packages()))

if (length(paquetes_faltantes) > 0) {
  install.packages(
    paquetes_faltantes,
    repos = "https://cloud.r-project.org"
  )
}

# Cargar paquetes; maps se usa mediante ggplot2::map_data().
invisible(
  lapply(setdiff(paquetes, "maps"), library, character.only = TRUE)
)

# RUTAS
root <- here::here() # Función here sirve para buscar la raíz de proyecto

data <- here::here("data", "raw")

processed <- here::here("data", "processed")

figures <- here::here("output", "figures")

tables <- here::here("output", "tables")

dir.create(figures, recursive = TRUE, showWarnings = FALSE)
dir.create(tables, recursive = TRUE, showWarnings = FALSE)

# IMPORTAR BASES
base <- readRDS(
  file.path(processed, "base.rds")
)

names(base)

# 1. CONFIGURACIÓN GRÁFICA COMÚN ============================================

# Paleta de la tesis. Los mapas conservan paletas específicas para
# distinguir las categorías del IDF, sin cambiar sus límites.
paleta_tesis <- c(
  azul = "#244A7D",
  gris = "#808080",
  gris_claro = "#A3ABB5",
  dorado = "#B8860B",
  texto = "#333333",
  texto_secundario = "#555555"
)

# Mantener el color de cada componente del SGP en ambas figuras.
paleta_sgp <- c(
  "Educación"                         = "#244A7D",
  "Salud"                             = "#2C659F",
  "Agua potable y saneamiento básico" = "#76A9D2",
  "Propósito general"                 = "#A3ABB5",
  "Asignaciones especiales"           = "#D4D9DF"
)

# Misma paleta y orden para las figuras del IDF por año.
paleta_anios_idf <- c(
  "2021" = "#B9BEC6",
  "2022" = "#7185A2",
  "2023" = "#244A7D"
)

# Tema común: fondo blanco, sin ninguna grilla, tipografía sans serif.
tema_tesis <- ggplot2::theme_minimal(
  base_size = 12,
  base_family = "sans"
) +
  ggplot2::theme(
    text = element_text(family = "sans", colour = paleta_tesis[["texto"]]),
    plot.title = element_blank(),
    plot.subtitle = element_blank(),
    
    panel.grid = element_blank(),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.minor.y = element_blank(),
    
    panel.border = element_blank(),
    # Ejes visibles, sin cuadrículas.
    axis.line = element_line(colour = "#555555", linewidth = 0.3),
    axis.line.x = element_line(colour = "#555555", linewidth = 0.3),
    axis.line.y = element_line(colour = "#555555", linewidth = 0.3),
    axis.ticks = element_line(colour = "#555555", linewidth = 0.3),
    axis.ticks.length = grid::unit(2, "mm"),
    
    axis.text.x = element_text(
      size = 10, colour = paleta_tesis[["texto_secundario"]],
      margin = margin(t = 5)
    ),
    axis.text.y = element_text(
      size = 10, colour = paleta_tesis[["texto_secundario"]],
      margin = margin(r = 5)
    ),
    axis.title.x = element_text(size = 11, margin = margin(t = 8)),
    axis.title.y = element_text(size = 11, margin = margin(r = 10)),
    
    legend.position = "bottom",
    legend.text = element_text(size = 10),
    legend.title = element_text(size = 10),
    legend.background = element_blank(),
    legend.key = element_blank(),
    legend.key.width = grid::unit(0.7, "cm"),
    
    strip.background = element_blank(),
    strip.text = element_text(size = 10, face = "bold"),
    panel.spacing = grid::unit(0.8, "lines"),
    
    plot.caption = element_text(
      hjust = 0, size = 9,
      colour = paleta_tesis[["texto_secundario"]],
      lineheight = 1.15, margin = margin(t = 10)
    ),
    plot.caption.position = "plot",
    panel.background = element_rect(fill = "white", colour = NA),
    plot.background = element_rect(fill = "white", colour = NA),
    plot.margin = margin(8, 12, 8, 8)
  )

# Variante cartográfica: mismo tema, sin coordenadas en los ejes.
tema_mapa_tesis <- tema_tesis +
  theme(
    axis.line = element_blank(),
    axis.line.x = element_blank(),
    axis.line.y = element_blank(),
    axis.ticks = element_blank(),
    axis.ticks.length = grid::unit(0, "mm"),
    axis.text.x = element_blank(),
    axis.text.y = element_blank(),
    axis.title.x = element_blank(),
    axis.title.y = element_blank(),
    legend.position = "right",
    legend.key.size = grid::unit(4, "mm")
  )

# Variante para las barras agrupadas del IDF.
tema_paneles_tesis <- tema_tesis +
  theme(
    axis.text.x = element_text(size = 8),
    strip.placement = "outside",
    strip.text.x = element_text(margin = margin(t = 7, b = 4)),
    legend.position = "none"
  )

mostrar_figuras <- interactive()

guardar_figura <- function(filename, plot, width, height, dpi = 300) {
  ruta_pdf <- paste0(tools::file_path_sans_ext(filename), ".pdf")
  
  ggplot2::ggsave(
    filename = ruta_pdf,
    plot = plot,
    device = grDevices::cairo_pdf,
    width = width, height = height, units = "in", bg = "white"
  )
  
  if (tolower(tools::file_ext(filename)) == "png") {
    ggplot2::ggsave(
      filename = filename, plot = plot,
      width = width, height = height, units = "in",
      dpi = dpi, bg = "white"
    )
  }
  
  if (mostrar_figuras) {
    tryCatch(
      print(plot),
      error = function(e) message(
        "No se pudo mostrar la figura en RStudio: ", conditionMessage(e),
        ". Revisa el PDF exportado."
      )
    )
  }
  
  invisible(ruta_pdf)
}

# 2. TABLAS Y ESTADÍSTICAS DESCRIPTIVAS ===================================

# 2.1. Estadísticas descriptivas: variables explicativas y de contexto

# 1. Variables seleccionadas
variables_tesis <- c(
  "sgp_total_real2023",
  "finan_credito_desemb_real2023",
  "y_corr_real2023",
  "g_func_real2023",
  "oficinas"
)

etiquetas_tesis <- c(
  sgp_total_real2023 = "SGP total",
  finan_credito_desemb_real2023 = "Desembolsos de crédito",
  y_corr_real2023 = "Ingresos corrientes",
  g_func_real2023 = "Funcionamiento",
  oficinas = "Oficinas bancarias"
)

# 2. Calcular las estadísticas
estadisticas <- base %>%
  select(all_of(variables_tesis)) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "valor"
  ) %>%
  mutate(
    valor = if_else(is.finite(valor), valor, NA_real_)
  ) %>%
  group_by(variable) %>%
  summarise(
    N = sum(!is.na(valor)),
    
    DE = if (sum(!is.na(valor)) < 2) {
      NA_real_
    } else {
      sd(valor, na.rm = TRUE)
    },
    
    Media = if (all(is.na(valor))) {
      NA_real_
    } else {
      mean(valor, na.rm = TRUE)
    },
    
    Mediana = if (all(is.na(valor))) {
      NA_real_
    } else {
      median(valor, na.rm = TRUE)
    },
    
    P75 = if (all(is.na(valor))) {
      NA_real_
    } else {
      unname(quantile(valor, probs = 0.75, na.rm = TRUE))
    },
    
    Maximo = if (all(is.na(valor))) {
      NA_real_
    } else {
      max(valor, na.rm = TRUE)
    },
    
    .groups = "drop"
  ) %>%
  arrange(match(variable, variables_tesis)) %>%
  mutate(
    variable = unname(etiquetas_tesis[variable])
  ) %>%
  select(variable, N, DE, Media, Mediana, Maximo, P75)

# 3. Crear la tabla
tabla_aer <- estadisticas %>%
  gt() %>%
  tab_header(
    title = "Tabla 1. Estadísticas descriptivas"
  ) %>%
  cols_label(
    variable = "Variable",
    N = "N",
    DE = "DE",
    Media = "Media",
    Mediana = "Mediana",
    P75 = "P75",
    Maximo = "Máximo"
  ) %>%
  fmt_number(
    columns = c(DE, Media, Mediana, P75, Maximo),
    decimals = 2,
    sep_mark = ".",
    dec_mark = ","
  ) %>%
  fmt_number(
    columns = N,
    decimals = 0,
    sep_mark = ".",
    dec_mark = ","
  ) %>%
  sub_missing(
    columns = everything(),
    missing_text = "—"
  ) %>%
  cols_width(
    variable ~ px(230),
    N ~ px(85),
    c(DE, Media, Mediana, P75) ~ px(125),
    Maximo ~ px(150)
  ) %>%
  cols_align(
    align = "left",
    columns = variable
  ) %>%
  cols_align(
    align = "right",
    columns = c(N, DE, Media, Mediana, P75, Maximo)
  ) %>%
  tab_source_note(
    source_note = paste(
      "Fuente: CEDE, DNP, DANE y Superintendencia Financiera.",
      "Cálculos propios."
    )
  ) %>%
  tab_source_note(
    source_note = paste(
      "Nota: Montos monetarios en millones de pesos de 2023;",
      "oficinas bancarias en número de oficinas.",
      "Se incluyen ceros y observaciones disponibles por variable.",
      "N: observaciones municipio-año; DE: desviación estándar;",
      "P75: percentil 75."
    )
  ) %>%
  tab_options(
    table.width = px(965),
    table.background.color = "white",
    table.font.names = "Times New Roman",
    table.font.size = px(14),
    
    heading.align = "left",
    heading.title.font.size = px(17),
    heading.title.font.weight = "normal",
    
    table.border.top.color = "black",
    table.border.top.width = px(1.5),
    table.border.bottom.style = "none",
    
    column_labels.border.bottom.color = "black",
    column_labels.border.bottom.width = px(1),
    
    table_body.border.bottom.color = "black",
    table_body.border.bottom.width = px(1.5),
    
    table_body.hlines.style = "none",
    table_body.vlines.style = "none",
    column_labels.vlines.style = "none",
    heading.border.bottom.style = "none",
    
    data_row.padding = px(8),
    source_notes.font.size = px(11),
    source_notes.padding = px(6)
  )

# 4. Visualizar
print(tabla_aer)

# 5. Guardar en output/tables

gt::gtsave(
  data = tabla_aer,
  filename = file.path(tables, "estadisticas.png"),
  vwidth = 1200,
  zoom = 2,
  expand = 25
)

# Mostrar la ruta del archivo
normalizePath(
  file.path(tables, "estadisticas.png"),
  winslash = "/"
)

# 2.2. Estadísticas descriptivas: variables dependientes

# 1. Variables seleccionadas
variables_dependientes <- c(
  "sostenibilidad_proxy",
  "dummy_credito",
  "desembolsos_pc_real2023",
  "recaudo_tributario_pc_real2023"
)

etiquetas_dependientes <- c(
  sostenibilidad_proxy = "Sostenibilidad aproximada (%)",
  dummy_credito = "Uso del crédito (0/1)",
  desembolsos_pc_real2023 = "Desembolsos por habitante",
  recaudo_tributario_pc_real2023 = "Recaudo tributario por habitante"
)

# 2. Calcular las estadísticas
estadisticas_dependientes <- base %>%
  select(all_of(variables_dependientes)) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "valor"
  ) %>%
  mutate(
    valor = if_else(is.finite(valor), valor, NA_real_)
  ) %>%
  group_by(variable) %>%
  summarise(
    N = sum(!is.na(valor)),
    
    DE = if (sum(!is.na(valor)) < 2) {
      NA_real_
    } else {
      sd(valor, na.rm = TRUE)
    },
    
    Media = if (all(is.na(valor))) {
      NA_real_
    } else {
      mean(valor, na.rm = TRUE)
    },
    
    Mediana = if (all(is.na(valor))) {
      NA_real_
    } else {
      median(valor, na.rm = TRUE)
    },
    
    Maximo = if (all(is.na(valor))) {
      NA_real_
    } else {
      max(valor, na.rm = TRUE)
    },
    
    P75 = if (all(is.na(valor))) {
      NA_real_
    } else {
      unname(quantile(valor, probs = 0.75, na.rm = TRUE))
    },
    
    .groups = "drop"
  ) %>%
  arrange(match(variable, variables_dependientes)) %>%
  mutate(
    variable = unname(etiquetas_dependientes[variable])
  ) %>%
  select(variable, N, DE, Media, Mediana, Maximo, P75)

# 3. Crear la tabla
tabla_dependientes <- estadisticas_dependientes %>%
  gt() %>%
  tab_header(
    title = "Tabla 2. Estadísticas descriptivas de las variables dependientes"
  ) %>%
  cols_label(
    variable = "Variable",
    N = "N",
    DE = "DE",
    Media = "Media",
    Mediana = "Mediana",
    Maximo = "Máximo",
    P75 = "P75"
  ) %>%
  fmt_number(
    columns = c(DE, Media, Mediana, Maximo, P75),
    decimals = 2,
    sep_mark = ".",
    dec_mark = ","
  ) %>%
  fmt_number(
    columns = N,
    decimals = 0,
    sep_mark = ".",
    dec_mark = ","
  ) %>%
  sub_missing(
    columns = everything(),
    missing_text = "—"
  ) %>%
  cols_width(
    variable ~ px(280),
    N ~ px(85),
    c(DE, Media, Mediana, P75) ~ px(125),
    Maximo ~ px(150)
  ) %>%
  cols_align(
    align = "left",
    columns = variable
  ) %>%
  cols_align(
    align = "right",
    columns = c(N, DE, Media, Mediana, Maximo, P75)
  ) %>%
  tab_source_note(
    source_note = "Fuente: Panel de Buen Gobierno del CEDE y población incorporada en la base. Cálculos propios."
  ) %>%
  tab_source_note(
    source_note = paste(
      "Nota: Variables monetarias por habitante en pesos de 2023.",
      "Uso del crédito: 1 si hay desembolsos positivos y 0 si son cero.",
      "La sostenibilidad es una aproximación, no el indicador oficial de la Ley 358.",
      "Se incluyen ceros; la cobertura varía por variable.",
      "N: observaciones municipio-año; DE: desviación estándar;",
      "P75: percentil 75."
    )
  ) %>%
  tab_options(
    table.width = px(1015),
    table.background.color = "white",
    table.font.names = "Times New Roman",
    table.font.size = px(14),
    
    heading.align = "left",
    heading.title.font.size = px(17),
    heading.title.font.weight = "normal",
    
    table.border.top.color = "black",
    table.border.top.width = px(1.5),
    table.border.bottom.style = "none",
    
    column_labels.border.bottom.color = "black",
    column_labels.border.bottom.width = px(1),
    
    table_body.border.bottom.color = "black",
    table_body.border.bottom.width = px(1.5),
    
    table_body.hlines.style = "none",
    table_body.vlines.style = "none",
    column_labels.vlines.style = "none",
    heading.border.bottom.style = "none",
    
    data_row.padding = px(8),
    source_notes.font.size = px(11),
    source_notes.padding = px(6)
  )

# 4. Visualizar
print(tabla_dependientes)

# 5. Guardar en output/tables

gt::gtsave(
  data = tabla_dependientes,
  filename = file.path(tables, "estadisticas_dependientes.png"),
  vwidth = 1300,
  zoom = 2,
  expand = 25
)

# Mostrar la ruta del archivo
normalizePath(
  file.path(tables, "estadisticas_dependientes.png"),
  winslash = "/"
)

# 2.3. Registro de desembolsos municipales, 2000–2023

grupos <- c(
  "Con algún desembolso positivo",
  "Cero desembolsos en los años con datos",
  "Sin información",
  "Registros negativos sin desembolsos positivos"
)

registro_municipal <- base %>%
  filter(between(ano, 2000, 2023), !is.na(codmpio)) %>%
  group_by(codmpio) %>%
  summarise(
    anios_con_dato = n_distinct(ano[is.finite(finan_credito_desemb_real2023)]),
    con_positivo = any(is.finite(finan_credito_desemb_real2023) &
                         finan_credito_desemb_real2023 > 0),
    con_negativo = any(is.finite(finan_credito_desemb_real2023) &
                         finan_credito_desemb_real2023 < 0),
    .groups = "drop"
  ) %>%
  mutate(grupo = case_when(
    anios_con_dato == 0 ~ grupos[3],
    con_positivo ~ grupos[1],
    con_negativo ~ grupos[4],
    TRUE ~ grupos[2]
  ))

total_municipios <- nrow(registro_municipal)
ceros_parciales <- sum(
  registro_municipal$grupo == grupos[2] &
    registro_municipal$anios_con_dato < 24
)

tabla_2 <- registro_municipal %>%
  count(grupo, name = "municipios") %>%
  arrange(match(grupo, grupos)) %>%
  mutate(proporcion = municipios / total_municipios) %>%
  bind_rows(tibble(grupo = "Total", municipios = total_municipios, proporcion = 1))

tabla_2_gt <- tabla_2 %>%
  gt::gt() %>%
  gt::tab_header(
    title = "Tabla 2. Registro de desembolsos municipales",
    subtitle = "Colombia, 2000–2023"
  ) %>%
  gt::cols_label(
    grupo = "Registro de desembolsos",
    municipios = "Municipios",
    proporcion = "% del total"
  ) %>%
  gt::cols_width(
    grupo ~ gt::px(280),
    municipios ~ gt::px(95),
    proporcion ~ gt::px(95)
  ) %>%
  gt::cols_align(align = "left", columns = grupo) %>%
  gt::cols_align(align = "right", columns = c(municipios, proporcion)) %>%
  gt::fmt_number(columns = municipios, decimals = 0, sep_mark = ",", dec_mark = ".") %>%
  gt::fmt_percent(columns = proporcion, decimals = 1, sep_mark = ",", dec_mark = ".") %>%
  gt::tab_style(
    style = gt::cell_text(weight = "bold"),
    locations = gt::cells_body(rows = grupo == "Total")
  ) %>%
  gt::tab_source_note(gt::html(
    "<i>Fuente:</i> Panel de Buen Gobierno del CEDE. Cálculos propios."
  )) %>%
  gt::tab_source_note(gt::html(paste0(
    "<i>Notas:</i> Los porcentajes se calculan sobre los ",
    format(total_municipios, big.mark = ",", decimal.mark = "."),
    " municipios de la base. De los municipios con desembolsos en cero, ",
    ceros_parciales, " tienen datos para menos de 24 años. ",
    "«Sin información» indica que faltan datos de desembolsos para todo el periodo."
  ))) %>%
  gt::tab_options(
    table.width = gt::px(470),
    table.align = "left",
    table.background.color = "white",
    table.font.names = "Times New Roman",
    table.font.size = gt::px(12),
    heading.align = "left",
    heading.title.font.size = gt::px(14),
    heading.title.font.weight = "normal",
    column_labels.font.weight = "bold",
    table.border.top.color = "black",
    column_labels.border.bottom.color = "black",
    table_body.border.bottom.color = "black",
    table_body.hlines.style = "none",
    heading.padding = gt::px(3),
    column_labels.padding = gt::px(4),
    data_row.padding = gt::px(3),
    source_notes.font.size = gt::px(10),
    source_notes.padding = gt::px(2)
  )

gt::gtsave(
  tabla_2_gt,
  filename = file.path(tables, "tabla_02_registro_desembolsos_compacta.png"),
  zoom = 2,
  expand = 12
)

tabla_2_gt

# 2.4. Mayores receptores del SGP por categoría

# Categoría de la Ley 617 registrada en 2023
categorias_2023 <- base %>%
  filter(ano == 2023, !is.na(codmpio), !is.na(categ_cgn)) %>%
  distinct(codmpio, categ_cgn)

# Indicadores del SGP por municipio, 2002–2023
ranking_sgp_categoria <- base %>%
  filter(between(ano, 2002, 2023), !is.na(codmpio)) %>%
  mutate(
    comparable = !is.na(sgp_total_real2023) &
      !is.na(y_total_real2023) & y_total_real2023 > 0
  ) %>%
  arrange(ano) %>%
  group_by(codmpio) %>%
  summarise(
    municipio = last(municipio[!is.na(municipio)]),
    depto = last(depto[!is.na(depto)]),
    anos_sgp = n_distinct(ano[!is.na(sgp_total_real2023)]),
    sgp_acumulado = sum(sgp_total_real2023, na.rm = TRUE) / 1e6,
    sgp_acumulado_pc = if (all(is.na(sgp_pc_real2023))) {
      NA_real_
    } else {
      sum(sgp_pc_real2023, na.rm = TRUE)
    },
    sgp_ingresos = if (any(comparable)) {
      100 * sum(sgp_total_real2023[comparable]) /
        sum(y_total_real2023[comparable])
    } else {
      NA_real_
    },
    .groups = "drop"
  ) %>%
  filter(anos_sgp > 0) %>%
  inner_join(
    categorias_2023,
    by = "codmpio",
    relationship = "many-to-one"
  ) %>%
  arrange(categ_cgn, desc(sgp_acumulado), codmpio) %>%
  group_by(categ_cgn) %>%
  mutate(puesto_categoria = row_number()) %>%
  ungroup()

# Primer puesto por categoría
sgp_slide <- ranking_sgp_categoria %>%
  filter(puesto_categoria == 1) %>%
  mutate(
    municipio = recode(
      str_to_title(municipio),
      "Bogota D C" = "Bogotá, D. C.",
      "Cucuta" = "Cúcuta",
      "San Andres De Tumaco" = "Tumaco",
      "Magangue" = "Magangué"
    )
  ) %>%
  select(
    categ_cgn, municipio, depto,
    sgp_acumulado, sgp_acumulado_pc, sgp_ingresos
  )

# Tabla estilo AER para la diapositiva
tabla_sgp_aer <- sgp_slide %>%
  gt::gt() %>%
  gt::tab_header(
    title = "Tabla 3. Mayores receptores del SGP por categoría municipal",
    subtitle = "2002–2023 · Categoría de la Ley 617 registrada en 2023"
  ) %>%
  gt::cols_label(
    categ_cgn = "Categoría",
    municipio = "Municipio",
    depto = "Departamento",
    sgp_acumulado = "SGP acumulado",
    sgp_acumulado_pc = gt::html("SGP acumulado<br>por habitante"),
    sgp_ingresos = gt::html("SGP / ingresos<br>totales (%)")
  ) %>%
  gt::fmt_number(
    columns = c(sgp_acumulado, sgp_ingresos),
    decimals = 2,
    sep_mark = ",",
    dec_mark = "."
  ) %>%
  gt::fmt_number(
    columns = sgp_acumulado_pc,
    decimals = 0,
    sep_mark = ","
  ) %>%
  gt::sub_missing(missing_text = "—") %>%
  gt::cols_width(
    categ_cgn ~ gt::px(75),
    municipio ~ gt::px(125),
    depto ~ gt::px(155),
    sgp_acumulado ~ gt::px(145),
    sgp_acumulado_pc ~ gt::px(175),
    sgp_ingresos ~ gt::px(165)
  ) %>%
  gt::cols_align(align = "center", columns = categ_cgn) %>%
  gt::cols_align(align = "left", columns = c(municipio, depto)) %>%
  gt::cols_align(
    align = "right",
    columns = c(sgp_acumulado, sgp_acumulado_pc, sgp_ingresos)
  ) %>%
  gt::tab_source_note(
    gt::md(paste(
      "*Fuente:* Panel de Buen Gobierno del CEDE y panel municipal",
      "del Banco de la República. Cálculos propios."
    ))
  ) %>%
  gt::tab_source_note(
    gt::md(paste(
      "*Nota:* Cifras en billones de pesos constantes de 2023.",
      "El acumulado por habitante suma los valores anuales en pesos de 2023.",
      "El porcentaje usa los mismos años con SGP observado e ingresos totales positivos."
    ))
  ) %>%
  gt::tab_options(
    table.width = gt::px(840),
    table.background.color = "white",
    table.font.names = "Times New Roman",
    table.font.size = gt::px(14),
    
    heading.align = "left",
    heading.title.font.size = gt::px(17),
    heading.title.font.weight = "normal",
    heading.subtitle.font.size = gt::px(12),
    heading.border.bottom.style = "none",
    
    table.border.top.color = "black",
    table.border.top.width = gt::px(1.5),
    table.border.bottom.style = "none",
    
    column_labels.font.weight = "bold",
    column_labels.border.bottom.color = "black",
    column_labels.border.bottom.width = gt::px(1),
    column_labels.vlines.style = "none",
    
    table_body.border.top.style = "none",
    table_body.border.bottom.color = "black",
    table_body.border.bottom.width = gt::px(1.5),
    table_body.hlines.style = "none",
    table_body.vlines.style = "none",
    
    data_row.padding = gt::px(5),
    column_labels.padding = gt::px(6),
    source_notes.font.size = gt::px(11),
    source_notes.padding = gt::px(4)
  )

# Exportar PNG

gt::gtsave(
  data = tabla_sgp_aer,
  filename = "tabla_03_sgp_por_categoria.png",
  path = tables,
  vwidth = 900,
  zoom = 2,
  expand = 12
)

# 2.5. Anexo: disponibilidad temporal de todas las variables

# 1. Identificar todos los años presentes en base
anios_base <- sort(unique(base$ano[!is.na(base$ano)]))

if (length(anios_base) == 0) {
  stop("La variable ano no contiene años disponibles.")
}

# Incluir años intermedios para identificar posibles vacíos
anios_revision <- seq(min(anios_base), max(anios_base))

cat(
  "Período presente en base:",
  min(anios_base), "a", max(anios_base), "\n"
)

cat(
  "Años presentes:",
  paste(anios_base, collapse = ", "), "\n"
)

# 2. Funciones de apoyo
# Los ceros cuentan como información válida
dato_valido <- function(x) {
  if (is.numeric(x)) {
    is.finite(x)
  } else {
    !is.na(x) & nzchar(trimws(as.character(x)))
  }
}

# Resumir años consecutivos: 2002–2010, 2013–2023
resumir_anios <- function(x) {
  x <- sort(unique(x))
  
  if (length(x) == 0) {
    return("Ninguno")
  }
  
  grupos <- cumsum(c(TRUE, diff(x) != 1))
  
  paste(
    vapply(
      split(x, grupos),
      function(z) {
        if (length(z) == 1) {
          as.character(z)
        } else {
          paste0(min(z), "–", max(z))
        }
      },
      character(1)
    ),
    collapse = ", "
  )
}

# 3. Revisar disponibilidad sin filtrar por período
# Se excluyen únicamente registros sin año o código municipal válido
base_revision <- base %>%
  filter(
    !is.na(ano),
    dato_valido(codmpio)
  )

variables_revision <- names(base)

# Convertir a indicadores de disponibilidad antes de pasar a formato largo
disponibilidad_larga <- base_revision %>%
  transmute(
    .anio_revision = ano,
    .municipio_revision = codmpio,
    across(
      all_of(variables_revision),
      dato_valido
    )
  ) %>%
  pivot_longer(
    cols = all_of(variables_revision),
    names_to = "variable",
    values_to = "disponible"
  )

# Contar municipios distintos, no filas
conteo_anual <- disponibilidad_larga %>%
  group_by(variable, ano = .anio_revision) %>%
  summarise(
    municipios_con_datos = n_distinct(
      .municipio_revision[disponible]
    ),
    .groups = "drop"
  )

cobertura_anual <- expand_grid(
  variable = variables_revision,
  ano = anios_revision
) %>%
  left_join(
    conteo_anual,
    by = c("variable", "ano")
  ) %>%
  mutate(
    municipios_con_datos = coalesce(
      municipios_con_datos, 0L
    )
  )

# 4. Resumen del período disponible por variable
resumen_disponibilidad <- cobertura_anual %>%
  group_by(variable) %>%
  summarise(
    primer_anio = if (any(municipios_con_datos > 0)) {
      min(ano[municipios_con_datos > 0])
    } else {
      NA_integer_
    },
    
    ultimo_anio = if (any(municipios_con_datos > 0)) {
      max(ano[municipios_con_datos > 0])
    } else {
      NA_integer_
    },
    
    numero_anios_con_datos = sum(
      municipios_con_datos > 0
    ),
    
    periodos_con_datos = resumir_anios(
      ano[municipios_con_datos > 0]
    ),
    
    # Vacíos únicamente entre el primer y último año con datos
    vacios_internos = if (any(municipios_con_datos > 0)) {
      resumir_anios(
        ano[
          municipios_con_datos == 0 &
            ano >= min(ano[municipios_con_datos > 0]) &
            ano <= max(ano[municipios_con_datos > 0])
        ]
      )
    } else {
      "Sin información"
    },
    
    .groups = "drop"
  ) %>%
  arrange(match(variable, variables_revision))

if (interactive()) View(resumen_disponibilidad)

print(
  resumen_disponibilidad,
  n = Inf,
  width = Inf
)

# 5. Detalle: municipios con datos por variable y año
tabla_municipios_por_anio <- cobertura_anual %>%
  pivot_wider(
    names_from = ano,
    values_from = municipios_con_datos,
    names_prefix = "anio_"
  ) %>%
  arrange(match(variable, variables_revision))

if (interactive()) View(tabla_municipios_por_anio)

# 3. GRÁFICOS Y MAPAS =====================================================

# Los cálculos y las comprobaciones de cobertura de cada figura se mantienen
# junto a su gráfico para que cada bloque pueda ejecutarse y revisarse.
# Los títulos de estas 13 figuras se incorporan directamente en Overleaf.

# 3.1. Evolución de los desembolsos de crédito municipal, 2002–2023

anios_credito <- 2002:2023

# 1. Seleccionar los desembolsos brutos a precios constantes

base_desembolsos <- base %>%
  filter(
    ano %in% anios_credito,
    !is.na(codmpio),
    is.finite(finan_credito_desemb_real2023)
  ) %>%
  distinct(
    codmpio,
    ano,
    finan_credito_desemb_real2023
  )

# Verificar duplicados municipio-año

if (anyDuplicated(base_desembolsos[c("codmpio", "ano")]) > 0) {
  stop("Hay desembolsos distintos para un mismo municipio y año.")
}

# 2. Sumar los desembolsos anuales y convertir de millones a billones

desembolsos_anuales <- base_desembolsos %>%
  group_by(ano) %>%
  summarise(
    municipios = n(),
    desembolsos_billones = sum(finan_credito_desemb_real2023) / 1e6,
    .groups = "drop"
  ) %>%
  complete(
    ano = anios_credito,
    fill = list(municipios = 0L)
  ) %>%
  arrange(ano)

print(desembolsos_anuales, n = Inf)

# 3. Seleccionar los años relevantes para el análisis
# Inicio de gobiernos municipales, máximo histórico
# y extremos del periodo de estudio

anios_destacados <- c(
  2002, 2004, 2008, 2012,
  2016, 2020, 2021, 2023
)

etiquetas_desembolsos <- desembolsos_anuales %>%
  filter(
    is.finite(desembolsos_billones),
    ano %in% anios_destacados
  ) %>%
  mutate(
    etiqueta = scales::label_number(
      accuracy = 0.01,
      decimal.mark = ",",
      big.mark = "."
    )(desembolsos_billones)
  )

# 4. Construir el gráfico con formato académico

grafico_desembolsos <- ggplot(
  desembolsos_anuales,
  aes(x = ano, y = desembolsos_billones)
) +
  
  # Serie de desembolsos
  geom_line(
    colour = paleta_tesis[["azul"]],
    linewidth = 0.85,
    na.rm = TRUE
  ) +
  
  # Puntos de la serie
  geom_point(
    colour = paleta_tesis[["azul"]],
    shape = 16,
    size = 2.1,
    na.rm = TRUE
  ) +
  
  # Etiquetas numéricas sin recuadros
  ggrepel::geom_text_repel(
    data = etiquetas_desembolsos,
    aes(label = etiqueta),
    direction = "y",
    nudge_y = 0.25,
    seed = 617,
    max.overlaps = Inf,
    box.padding = 0.25,
    point.padding = 0.20,
    segment.colour = NA,
    colour = paleta_tesis[["azul"]],
    family = "sans",
    size = 3.5
  ) +
  
  # Eje horizontal
  scale_x_continuous(
    breaks = seq(2002, 2023, by = 3),
    minor_breaks = NULL,
    expand = expansion(add = c(0.6, 0.6))
  ) +
  
  # Eje vertical
  scale_y_continuous(
    breaks = seq(0, 6, by = 2),
    minor_breaks = NULL,
    labels = scales::label_number(
      decimal.mark = ",",
      big.mark = "."
    ),
    expand = expansion(mult = c(0, 0.12))
  ) +
  
  expand_limits(y = 0) +
  
  # Unidades, fuente y nota
  # El título se incorpora directamente en Overleaf
  
  labs(
    x = NULL,
    y = "Billones de pesos constantes de 2023",
    caption = paste(
      "Fuente: Panel Buen Gobierno del CEDE. Cálculos propios.",
      "Nota: Suma anual de los desembolsos de crédito de los municipios colombianos.",
      sep = "\n"
    )
  ) +
  
  # Formato académico
  tema_tesis

# Exportar y previsualizar
guardar_figura(
  filename = file.path(
    figures,
    "desembolsos_credito_municipal_real_2002_2023.pdf"
  ),
  plot = grafico_desembolsos,
  width = 9,
  height = 4.5
)

# 3.2. Diez municipios con mayores desembolsos acumulados, 2002–2023

# 1. Seleccionar los desembolsos municipales

panel_desembolsos <- base %>%
  filter(
    between(ano, 2002, 2023),
    !is.na(codmpio),
    is.finite(finan_credito_desemb_real2023)
  ) %>%
  distinct(
    codmpio,
    ano,
    municipio,
    depto,
    finan_credito_desemb_real2023
  )

# Verificar duplicados municipio-año

if (anyDuplicated(panel_desembolsos[c("codmpio", "ano")]) > 0) {
  stop("Hay registros distintos para un mismo municipio y año.")
}

# 2. Identificar los diez municipios con mayores desembolsos

top10_desembolsos <- panel_desembolsos %>%
  group_by(codmpio) %>%
  summarise(
    municipio = last(municipio, order_by = ano),
    depto = last(depto, order_by = ano, na_rm = TRUE),
    desembolsos_billones = sum(finan_credito_desemb_real2023) / 1e6,
    .groups = "drop"
  ) %>%
  arrange(desc(desembolsos_billones), codmpio) %>%
  slice_head(n = 10) %>%
  mutate(
    etiqueta = case_when(
      codmpio == 11001 ~ "Bogotá D. C.",
      codmpio == 5001  ~ "Medellín",
      codmpio == 54001 ~ "Cúcuta",
      
      grepl("^san vicente", municipio, ignore.case = TRUE) &
        !is.na(depto) ~
        paste0(
          stringr::str_to_title(municipio, locale = "es"),
          " (",
          stringr::str_to_title(depto, locale = "es"),
          ")"
        ),
      
      TRUE ~ stringr::str_to_title(municipio, locale = "es")
    ),
    
    # Ordenar los municipios de mayor a menor
    etiqueta = factor(
      etiqueta,
      levels = rev(etiqueta)
    ),
    
    # Diferenciar Bogotá del resto de municipios
    grupo = if_else(
      codmpio == 11001,
      "Bogotá",
      "Otros municipios"
    ),
    
    # Formato de las etiquetas numéricas
    monto_etiqueta = scales::label_number(
      accuracy = 0.01,
      decimal.mark = ",",
      big.mark = "."
    )(desembolsos_billones)
  )

print(top10_desembolsos, n = Inf)

# 3. Identificar el periodo de análisis

periodo <- paste(
  range(panel_desembolsos$ano),
  collapse = "–"
)

# 4. Construir el gráfico con formato académico

grafico_top10_desembolsos <- ggplot(
  top10_desembolsos,
  aes(
    x = desembolsos_billones,
    y = etiqueta,
    fill = grupo
  )
) +
  
  # Barras horizontales
  geom_col(
    width = 0.65,
    colour = NA
  ) +
  
  # Etiquetas numéricas sin recuadros
  geom_text(
    aes(label = monto_etiqueta),
    hjust = -0.20,
    size = 3.8,
    family = "sans",
    colour = "#25282D"
  ) +
  
  # Colores consistentes con la tesis
  scale_fill_manual(
    values = c(
      "Bogotá" = paleta_tesis[["azul"]],
      "Otros municipios" = paleta_tesis[["gris_claro"]]
    ),
    guide = "none"
  ) +
  
  # Escala del eje horizontal
  scale_x_continuous(
    breaks = scales::breaks_pretty(n = 5),
    minor_breaks = NULL,
    labels = scales::label_number(
      decimal.mark = ",",
      big.mark = "."
    ),
    expand = expansion(mult = c(0, 0.18))
  ) +
  
  # Unidades, fuente y nota
  # El título se incorpora directamente en Overleaf
  labs(
    x = "Billones de pesos constantes de 2023",
    y = NULL,
    caption = paste(
      "Fuente: Panel Buen Gobierno del CEDE. Cálculos propios.",
      paste0(
        "Nota: Desembolsos de crédito acumulados durante el periodo ",
        periodo, "."
      ),
      sep = "\n"
    )
  ) +
  
  # Formato académico
  tema_tesis +
  theme(legend.position = "none")

# Exportar y previsualizar
guardar_figura(
  filename = file.path(
    figures,
    "figura_01_desembolsos_top10.pdf"
  ),
  plot = grafico_top10_desembolsos,
  width = 9,
  height = 5.5
)

# 3.3. Participación de los rubros en los ingresos municipales, 2002–2023

anios_ingresos <- 2002:2023

rubros_ingresos <- c(
  y_corr = "Ingresos corrientes",
  y_cap_transf = "Transferencias",
  y_cap_cofinan = "Cofinanciación",
  finan_credito_desemb = "Desembolsos de crédito"
)

variables_ingresos <- c("y_total", names(rubros_ingresos))

faltantes <- setdiff(
  c("codmpio", "ano", variables_ingresos),
  names(base)
)

if (length(faltantes) > 0) {
  stop(
    "Faltan columnas en base: ",
    paste(faltantes, collapse = ", ")
  )
}

# 1. Seleccionar municipios con datos para las cuatro series

base_ingresos_credito <- base %>%
  select(
    codmpio,
    ano,
    all_of(variables_ingresos)
  ) %>%
  filter(
    ano %in% anios_ingresos,
    !is.na(codmpio),
    y_total > 0,
    if_all(all_of(variables_ingresos), is.finite)
  ) %>%
  distinct()

if (anyDuplicated(base_ingresos_credito[c("codmpio", "ano")]) > 0) {
  stop("Hay registros distintos para un mismo municipio y año.")
}

# 2. Calcular los agregados anuales y revisar la cobertura

ingresos_credito_anual <- base_ingresos_credito %>%
  group_by(ano) %>%
  summarise(
    municipios = n(),
    across(all_of(variables_ingresos), sum),
    .groups = "drop"
  ) %>%
  complete(
    ano = anios_ingresos,
    fill = list(municipios = 0L)
  ) %>%
  arrange(ano)

print(
  select(ingresos_credito_anual, ano, municipios),
  n = Inf
)

# 3. Calcular la participación en los ingresos totales

series_ingresos <- ingresos_credito_anual %>%
  pivot_longer(
    cols = all_of(names(rubros_ingresos)),
    names_to = "rubro",
    values_to = "monto"
  ) %>%
  mutate(
    participacion = 100 * monto / y_total,
    
    serie = factor(
      rubro,
      levels = names(rubros_ingresos),
      labels = unname(rubros_ingresos)
    )
  )

# 4. Preparar las etiquetas directas de 2023

etiquetas_ingresos <- series_ingresos %>%
  filter(
    ano == 2023,
    is.finite(participacion)
  ) %>%
  mutate(
    
    porcentaje = scales::label_number(
      accuracy = 0.1,
      decimal.mark = ",",
      suffix = " %"
    )(participacion),
    
    nombre_corto = case_when(
      rubro == "y_corr" ~ "Ingresos corrientes",
      rubro == "y_cap_transf" ~ "Transferencias",
      rubro == "y_cap_cofinan" ~ "Cofinanciación",
      rubro == "finan_credito_desemb" ~ "Crédito"
    ),
    
    etiqueta = paste(
      nombre_corto,
      porcentaje,
      sep = "\n"
    ),
    
    # Separar las etiquetas de las series inferiores
    posicion_y = case_when(
      rubro == "finan_credito_desemb" ~ participacion + 1.5,
      rubro == "y_cap_cofinan" ~ participacion - 0.5,
      TRUE ~ participacion
    )
  )

# 5. Definir la jerarquía visual de las series

# Paleta de colores
colores_ingresos <- c(
  "Ingresos corrientes" = paleta_tesis[["gris"]],
  "Transferencias" = paleta_tesis[["azul"]],
  "Cofinanciación" = paleta_tesis[["gris_claro"]],
  "Desembolsos de crédito" = paleta_tesis[["dorado"]]
)

# Grosor de las líneas
grosores_ingresos <- c(
  "Ingresos corrientes" = 0.65,
  "Transferencias" = 1.05,
  "Cofinanciación" = 0.65,
  "Desembolsos de crédito" = 1.05
)

# Tipos de línea
tipos_linea <- c(
  "Ingresos corrientes" = "solid",
  "Transferencias" = "solid",
  "Cofinanciación" = "dashed",
  "Desembolsos de crédito" = "solid"
)

# 6. Construir el gráfico con formato académico

grafico_ingresos_credito <- ggplot(
  series_ingresos,
  aes(
    x = ano,
    y = participacion,
    colour = serie
  )
) +
  
  # Líneas de las cuatro series
  geom_line(
    aes(
      linewidth = serie,
      linetype = serie
    ),
    lineend = "round",
    linejoin = "round",
    na.rm = TRUE
  ) +
  
  # Puntos correspondientes a 2023
  geom_point(
    data = etiquetas_ingresos,
    size = 2,
    shape = 16,
    show.legend = FALSE
  ) +
  
  # Etiquetas directas al final de cada serie
  geom_text(
    data = etiquetas_ingresos,
    aes(
      y = posicion_y,
      label = etiqueta
    ),
    nudge_x = 0.45,
    hjust = 0,
    vjust = 0.5,
    family = "sans",
    size = 3.3,
    lineheight = 1.05,
    show.legend = FALSE
  ) +
  
  # Colores
  scale_colour_manual(
    values = colores_ingresos,
    guide = "none"
  ) +
  
  # Grosor de las líneas
  scale_linewidth_manual(
    values = grosores_ingresos,
    guide = "none"
  ) +
  
  # Tipos de línea
  scale_linetype_manual(
    values = tipos_linea,
    guide = "none"
  ) +
  
  # Eje horizontal: años cada tres años
  scale_x_continuous(
    breaks = seq(2002, 2023, by = 3),
    minor_breaks = NULL,
    expand = expansion(add = c(0.4, 4.8))
  ) +
  
  # Eje vertical: referencias cada 20 puntos porcentuales
  scale_y_continuous(
    breaks = scales::breaks_width(20),
    minor_breaks = NULL,
    labels = scales::label_number(
      decimal.mark = ",",
      suffix = " %"
    ),
    expand = expansion(mult = c(0.025, 0.08))
  ) +
  
  expand_limits(y = 0) +
  
  # Unidades, fuente y nota
  # El título y la numeración se incorporan en Overleaf
  
  labs(
    x = NULL,
    y = "Participación en los ingresos totales",
    
    caption = paste(
      "Fuente: Panel Buen Gobierno del CEDE. Cálculos propios.",
      "Nota: Participación de cada rubro en los ingresos totales agregados de los municipios.",
      "Los desembolsos corresponden a flujos brutos de crédito interno y externo.",
      sep = "\n"
    )
  ) +
  
  # Tema académico minimalista
  tema_tesis +
  theme(legend.position = "none")

# Exportar y previsualizar
guardar_figura(
  filename = file.path(
    figures,
    "ingresos_municipales_y_credito_2002_2023.pdf"
  ),
  plot = grafico_ingresos_credito,
  width = 9,
  height = 4.5
)

# 3.4. Mapa y distribución de los rangos del IDF, 2023

# 1. Seleccionar el año y clasificar el IDF
anio_idf <- 2023

rangos_idf <- c(
  "Deterioro (<40)",
  "Riesgo (40 a <60)",
  "Vulnerable (60 a <70)",
  "Solvente (70 a <80)",
  "Sostenible (≥80)"
)

colores_idf <- setNames(
  c("#B65B5B", "#CB914D", "#9977A5", "#78AD96", "#34765E"),
  rangos_idf
)

idf_municipal <- base %>%
  filter(ano == anio_idf, !is.na(codmpio)) %>%
  transmute(
    codigo_dane = stringr::str_pad(
      trimws(as.character(codmpio)), width = 5, pad = "0"
    ),
    idf = as.numeric(sub(",", ".", as.character(df2_nuevoidf), fixed = TRUE))
  ) %>%
  filter(is.finite(idf)) %>%
  distinct() %>%
  mutate(
    rango_idf = cut(
      idf,
      breaks = c(-Inf, 40, 60, 70, 80, Inf),
      labels = rangos_idf,
      right = FALSE
    )
  )

if (nrow(idf_municipal) == 0) {
  stop("No hay puntajes válidos del IDF para ", anio_idf, ".")
}

if (anyDuplicated(idf_municipal$codigo_dane) > 0) {
  stop("Hay municipios con más de un puntaje del IDF para ", anio_idf, ".")
}

# 2. Cargar los límites municipales y unirlos con el IDF
ruta_municipios <- here::here(
  "data", "raw", "MGN_ADM_MPIO_GRAFICO (Geopackage).gpkg"
)

if (!file.exists(ruta_municipios)) {
  stop("No se encontró el GeoPackage en: ", ruta_municipios)
}

municipios_col <- sf::st_read(ruta_municipios, quiet = TRUE)

municipios_idf <- municipios_col %>%
  mutate(
    codigo_dane = stringr::str_pad(
      trimws(as.character(mpio_cdpmp)), width = 5, pad = "0"
    )
  ) %>%
  left_join(
    idf_municipal,
    by = "codigo_dane",
    relationship = "many-to-one"
  )

sin_poligono <- anti_join(
  idf_municipal,
  sf::st_drop_geometry(municipios_idf),
  by = "codigo_dane"
)

message("Municipios con IDF sin coincidencia en la capa: ", nrow(sin_poligono))

# 3. Dibujar el mapa de rangos del IDF
mapa_idf <- ggplot(municipios_idf) +
  geom_sf(
    aes(fill = rango_idf),
    colour = "#777777",
    linewidth = 0.12
  ) +
  scale_fill_manual(
    values = colores_idf,
    breaks = rangos_idf,
    drop = FALSE,
    na.value = "#E5E5E5"
  ) +
  labs(
    fill = "Rango del IDF",
    caption = paste(
      "Fuente: CEDE (IDF) y DANE (cartografía municipal). Cálculos propios.",
      "Nota: El gris indica polígonos sin puntaje asociado.",
      sep = "\n"
    )
  ) +
  tema_mapa_tesis

# 4. Graficar la distribución de municipios por rango
formato_pct <- scales::label_percent(accuracy = 0.1, decimal.mark = ",")

distribucion_idf <- idf_municipal %>%
  count(rango_idf, name = "municipios", .drop = FALSE) %>%
  arrange(municipios, rango_idf) %>%
  mutate(
    porcentaje = municipios / sum(municipios),
    etiqueta = paste0(formato_pct(porcentaje), "\n", municipios),
    rango_grafico = factor(rango_idf, levels = as.character(rango_idf))
  )

grafico_idf <- ggplot(
  distribucion_idf,
  aes(x = porcentaje, y = rango_grafico, fill = rango_idf)
) +
  geom_col(width = 0.7, show.legend = FALSE) +
  geom_text(aes(label = etiqueta), hjust = -0.15, size = 3.5, family = "sans") +
  scale_fill_manual(values = colores_idf) +
  scale_x_continuous(
    labels = scales::label_percent(accuracy = 1),
    expand = expansion(mult = c(0, 0.16))
  ) +
  labs(
    x = "Porcentaje de municipios con IDF",
    y = NULL,
    caption = "Fuente: CEDE. Cálculos propios."
  ) +
  tema_tesis

# Exportar y previsualizar
guardar_figura(
  filename = file.path(figures, paste0("mapa_rangos_idf_", anio_idf, ".png")),
  plot = mapa_idf,
  width = 8, height = 7, dpi = 300
)

guardar_figura(
  filename = file.path(figures, paste0("distribucion_rangos_idf_", anio_idf, ".png")),
  plot = grafico_idf,
  width = 9, height = 4.6, dpi = 300
)

# 3.5. IDF municipal promedio por región, 2021–2023

anios_idf <- 2021:2023

regiones_idf <- c(
  gorinoquia = "Orinoquía",
  gandina = "Andina",
  gpacifica = "Pacífica",
  gcaribe = "Caribe",
  gamazonia = "Amazonía"
)

orden_regiones <- c("Nacional", unname(regiones_idf))

# 1. Preparar un puntaje de IDF por municipio y año
idf_panel_regional <- base %>%
  filter(ano %in% anios_idf, !is.na(codmpio)) %>%
  transmute(
    codmpio,
    ano,
    idf = as.numeric(sub(",", ".", as.character(df2_nuevoidf), fixed = TRUE)),
    across(
      all_of(names(regiones_idf)),
      ~ as.character(.x) %in% c("1", "TRUE")
    )
  ) %>%
  filter(is.finite(idf)) %>%
  distinct()

if (anyDuplicated(idf_panel_regional[c("codmpio", "ano")]) > 0) {
  stop("Hay registros distintos de IDF o región para un mismo municipio y año.")
}

# 2. Identificar la región de cada municipio
idf_regiones <- idf_panel_regional %>%
  pivot_longer(
    cols = all_of(names(regiones_idf)),
    names_to = "variable_region",
    values_to = "pertenece"
  ) %>%
  filter(pertenece) %>%
  mutate(region = unname(regiones_idf[variable_region]))

if (anyDuplicated(idf_regiones[c("codmpio", "ano")]) > 0) {
  stop("Hay municipios asignados a más de una región en el mismo año.")
}

# 3. Calcular los promedios regionales y el nacional
promedio_regional <- idf_regiones %>%
  group_by(region, ano) %>%
  summarise(idf_promedio = mean(idf), .groups = "drop")

promedio_nacional <- idf_panel_regional %>%
  group_by(ano) %>%
  summarise(idf_promedio = mean(idf), .groups = "drop") %>%
  mutate(region = "Nacional")

idf_promedios <- bind_rows(promedio_nacional, promedio_regional) %>%
  mutate(
    region = factor(region, levels = orden_regiones),
    anio_grafico = factor(ano, levels = anios_idf),
    etiqueta = formatC(
      idf_promedio, format = "f", digits = 1, decimal.mark = ","
    )
  )

# 4. Graficar
grafico_idf_regional <- ggplot(
  idf_promedios,
  aes(x = anio_grafico, y = idf_promedio, fill = anio_grafico)
) +
  geom_col(width = 0.82) +
  geom_text(
    aes(label = etiqueta),
    vjust = -0.4,
    size = 3.2,
    colour = "grey20",
    family = "sans"
  ) +
  facet_wrap(
    vars(region),
    nrow = 1,
    strip.position = "bottom",
    drop = FALSE
  ) +
  scale_x_discrete(drop = FALSE) +
  scale_y_continuous(
    breaks = seq(0, 100, by = 20),
    expand = expansion(mult = c(0, 0.12))
  ) +
  scale_fill_manual(
    values = paleta_anios_idf
  ) +
  labs(
    x = NULL,
    y = "Puntaje promedio del IDF",
    caption = paste(
      "Fuente: CEDE. Cálculos propios.",
      "Nota: Promedio de los municipios con puntaje disponible en cada año.",
      sep = "\n"
    )
  ) +
  tema_paneles_tesis

# Exportar y previsualizar
guardar_figura(
  filename = file.path(figures, "idf_promedio_por_region_2021_2023.png"),
  plot = grafico_idf_regional,
  width = 12,
  height = 5,
  dpi = 300
)

# 3.6. IDF municipal promedio por categoría de la Ley 617, 2021–2023

# 1. Preparar un puntaje y una categoría por municipio y año
idf_panel_categoria <- base %>%
  filter(ano %in% anios_idf, !is.na(codmpio)) %>%
  transmute(
    codmpio,
    ano,
    idf = as.numeric(sub(",", ".", as.character(df2_nuevoidf), fixed = TRUE)),
    codigo_categoria = as.integer(categ_cgn)
  ) %>%
  filter(is.finite(idf), codigo_categoria %in% 0:6) %>%
  transmute(
    codmpio,
    ano,
    idf,
    categoria = factor(
      codigo_categoria,
      levels = 0:6,
      labels = c("Especial", paste("Categoría", 1:6))
    )
  ) %>%
  distinct()

if (anyDuplicated(idf_panel_categoria[c("codmpio", "ano")]) > 0) {
  stop("Hay registros distintos de IDF o categoría para un mismo municipio y año.")
}

# 2. Revisar la cobertura por año
cobertura_idf_categoria <- idf_panel_categoria %>%
  count(ano, name = "municipios") %>%
  complete(ano = anios_idf, fill = list(municipios = 0L)) %>%
  arrange(ano)

print(cobertura_idf_categoria)

# 3. Calcular el promedio por categoría y año
idf_promedio_categoria <- idf_panel_categoria %>%
  group_by(categoria, ano) %>%
  summarise(idf_promedio = mean(idf), .groups = "drop") %>%
  complete(categoria, ano = anios_idf) %>%
  mutate(
    anio_grafico = factor(ano, levels = anios_idf),
    etiqueta = if_else(
      is.na(idf_promedio),
      NA_character_,
      formatC(idf_promedio, format = "f", digits = 1, decimal.mark = ",")
    )
  )

# 4. Graficar barras verticales agrupadas por categoría
grafico_idf_categoria <- ggplot(
  idf_promedio_categoria,
  aes(x = anio_grafico, y = idf_promedio, fill = anio_grafico)
) +
  geom_col(width = 0.82, na.rm = TRUE) +
  geom_text(
    aes(label = etiqueta),
    vjust = -0.5,
    size = 3.2,
    colour = "grey20",
    na.rm = TRUE,
    family = "sans"
  ) +
  facet_wrap(vars(categoria), nrow = 1, strip.position = "bottom") +
  scale_x_discrete(drop = FALSE) +
  scale_y_continuous(
    labels = scales::label_number(decimal.mark = ","),
    expand = expansion(mult = c(0, 0.12))
  ) +
  expand_limits(y = 0) +
  scale_fill_manual(
    values = paleta_anios_idf
  ) +
  labs(
    x = NULL,
    y = "Puntaje promedio del IDF",
    caption = paste(
      "Fuente: CEDE y Banco de la República. Cálculos propios.",
      "Nota: Promedio de los municipios con IDF y categoría disponibles en cada año.",
      sep = "\n"
    )
  ) +
  tema_paneles_tesis

# Exportar y previsualizar
guardar_figura(
  filename = file.path(figures, "idf_promedio_por_categoria_617_2021_2023.png"),
  plot = grafico_idf_categoria,
  width = 12,
  height = 4.8,
  dpi = 300
)

# 3.7. Mapa de desembolsos de crédito municipal, 2023

# 1. Clasificar los municipios según sus desembolsos de 2023
desembolsos_municipales_2023 <- base %>%
  filter(ano == 2023, !is.na(codmpio)) %>%
  transmute(
    codigo_dane = stringr::str_pad(
      trimws(as.character(codmpio)), width = 5, pad = "0"
    ),
    finan_credito_desemb
  ) %>%
  distinct() %>%
  mutate(
    recibio_desembolsos = case_when(
      !is.finite(finan_credito_desemb) ~ NA_character_,
      finan_credito_desemb > 0 ~ "Sí",
      finan_credito_desemb == 0 ~ "No",
      TRUE ~ NA_character_
    )
  )

if (anyDuplicated(desembolsos_municipales_2023$codigo_dane) > 0L) {
  stop("Hay municipios con más de un valor de desembolsos en 2023.")
}

# 2. Leer la misma cartografía municipal del apartado 3.4
ruta_municipios <- here::here(
  "data", "raw", "MGN_ADM_MPIO_GRAFICO (Geopackage).gpkg"
)

municipios_col <- sf::st_read(ruta_municipios, quiet = TRUE)

# 3. Unir la clasificación a los polígonos
mapa_desembolsos_2023 <- municipios_col %>%
  mutate(
    codigo_dane = stringr::str_pad(
      trimws(as.character(mpio_cdpmp)), width = 5, pad = "0"
    )
  ) %>%
  left_join(
    select(desembolsos_municipales_2023, codigo_dane, recibio_desembolsos),
    by = "codigo_dane",
    relationship = "many-to-one"
  ) %>%
  mutate(
    recibio_desembolsos = factor(recibio_desembolsos, levels = c("Sí", "No"))
  )

# Revisar la cobertura del mapa
mapa_desembolsos_2023 %>%
  sf::st_drop_geometry() %>%
  distinct(codigo_dane, recibio_desembolsos) %>%
  count(recibio_desembolsos, name = "municipios") %>%
  print()

# 4. Dibujar el mapa
grafico_mapa_desembolsos_2023 <- ggplot(mapa_desembolsos_2023) +
  geom_sf(
    aes(fill = recibio_desembolsos),
    colour = "#AAB2BE",
    linewidth = 0.12
  ) +
  scale_fill_manual(
    values = c("Sí" = paleta_tesis[["azul"]], "No" = "#C9CED6"),
    breaks = c("Sí", "No"),
    na.value = "transparent",
    na.translate = FALSE,
    drop = FALSE
  ) +
  labs(
    fill = "¿Recibió desembolsos?",
    caption = paste(
      "Fuente: CEDE y DANE (cartografía municipal). Cálculos propios.",
      sep = "\n"
    )
  ) +
  tema_mapa_tesis

# Exportar y previsualizar
guardar_figura(
  filename = file.path(figures, "mapa_desembolsos_credito_municipal_2023.png"),
  plot = grafico_mapa_desembolsos_2023,
  width = 8,
  height = 7,
  dpi = 300
)

# 3.8. Amortizaciones como porcentaje del PIB municipal, 2000–2009

amortizaciones_pct_pib <- base %>%
  filter(
    between(ano, 2000, 2009),
    !is.na(codmpio),
    is.finite(finan_credito_amort_real2023),
    is.finite(pib_total_real2023),
    pib_total_real2023 > 0
  ) %>%
  group_by(ano) %>%
  summarise(
    municipios = n_distinct(codmpio),
    amortizaciones_millones_2023 = sum(finan_credito_amort_real2023),
    pib_millones_2023 = sum(pib_total_real2023),
    pct_pib = 100 * amortizaciones_millones_2023 / pib_millones_2023,
    .groups = "drop"
  )

print(amortizaciones_pct_pib, n = Inf)

formato_pct <- scales::label_number(
  accuracy = 0.01,
  decimal.mark = ",",
  suffix = " %"
)

figura_amortizaciones_pct_pib <- ggplot(
  amortizaciones_pct_pib,
  aes(x = factor(ano, levels = 2000:2009), y = pct_pib)
) +
  geom_col(fill = paleta_tesis[["azul"]], width = 0.65) +
  geom_text(
    aes(label = formato_pct(pct_pib)),
    vjust = -0.5,
    color = paleta_tesis[["azul"]],
    size = 3.5,
    family = "sans"
  ) +
  scale_x_discrete(drop = FALSE) +
  scale_y_continuous(
    labels = formato_pct,
    expand = expansion(mult = c(0, 0.16))
  ) +
  labs(
    x = NULL,
    y = "Amortizaciones / PIB (%)",
    caption = "Fuente: Panel Municipal del CEDE. Cálculos propios."
  ) +
  tema_tesis

guardar_figura(
  file.path(figures, "amortizaciones_pct_pib_municipal_2000_2009.png"),
  plot = figura_amortizaciones_pct_pib,
  width = 9,
  height = 4.8,
  dpi = 300
)

# 3.9. SGP como porcentaje del PIB municipal, 2002–2009

sgp_pct_pib <- base %>%
  filter(
    between(ano, 2002, 2009),
    !is.na(codmpio),
    is.finite(sgp_total_real2023),
    is.finite(pib_total_real2023),
    pib_total_real2023 > 0
  ) %>%
  group_by(ano) %>%
  summarise(
    municipios = n_distinct(codmpio),
    sgp_millones_2023 = sum(sgp_total_real2023),
    pib_millones_2023 = sum(pib_total_real2023),
    pct_pib = 100 * sgp_millones_2023 / pib_millones_2023,
    .groups = "drop"
  )

print(sgp_pct_pib, n = Inf)

formato_pct <- scales::label_number(
  accuracy = 0.01,
  decimal.mark = ",",
  suffix = " %"
)

figura_sgp_pct_pib <- ggplot(
  sgp_pct_pib,
  aes(x = factor(ano, levels = 2002:2009), y = pct_pib)
) +
  geom_col(fill = paleta_tesis[["azul"]], width = 0.65) +
  geom_text(
    aes(label = formato_pct(pct_pib)),
    vjust = -0.5,
    color = paleta_tesis[["azul"]],
    size = 3.5,
    family = "sans"
  ) +
  scale_x_discrete(drop = FALSE) +
  scale_y_continuous(
    labels = formato_pct,
    expand = expansion(mult = c(0, 0.16))
  ) +
  labs(
    x = NULL,
    y = "SGP / PIB (%)",
    caption = paste(
      "Fuente: Panel Municipal del CEDE. Cálculos propios.",
      sep = "\n"
    )
  ) +
  tema_tesis

guardar_figura(
  file.path(figures, "sgp_pct_pib_municipal_2002_2009.png"),
  plot = figura_sgp_pct_pib,
  width = 9,
  height = 4.8,
  dpi = 300
)

# 3.10. Composición promedio del SGP por categoría de la Ley 617, 2003–2010

categorias_617 <- c("Especial", as.character(1:6))

# 1. Definir los componentes y los colores
componentes_sgp <- c(
  "Educación"                         = "sgp_educaciontot",
  "Salud"                            = "sgp_saludtot",
  "Agua potable y saneamiento básico" = "sgp_agua",
  "Propósito general"                = "sgp_propgeneraltot"
)

colores_sgp <- paleta_sgp[names(componentes_sgp)]

# Verificar las variables necesarias
variables_requeridas <- c(
  "ano", "categ_cgn", unname(componentes_sgp)
)

faltantes <- setdiff(variables_requeridas, names(base))

if (length(faltantes) > 0) {
  stop(
    paste(
      "Faltan estas variables en base:",
      paste(faltantes, collapse = ", "),
      ". Revisa sus nombres en componentes_sgp."
    ),
    call. = FALSE
  )
}

# 2. Seleccionar los registros y estandarizar las categorías
sgp_base <- base %>%
  filter(ano %in% 2003:2010) %>%
  mutate(
    categoria_original = trimws(as.character(categ_cgn)),
    categoria = case_when(
      categoria_original %in% c("0", "Especial", "ESPECIAL") ~ "Especial",
      categoria_original %in% as.character(1:6) ~ categoria_original,
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(categoria))

# Verificar valores negativos o infinitos
if (
  any(
    vapply(
      sgp_base[unname(componentes_sgp)],
      function(x) any(!is.na(x) & (!is.finite(x) | x < 0)),
      logical(1)
    )
  )
) {
  stop(
    "Existen valores negativos o infinitos en los componentes del SGP.",
    call. = FALSE
  )
}

# Incluir únicamente municipios-año con los cuatro componentes
sgp_base <- sgp_base %>%
  filter(
    if_all(
      all_of(unname(componentes_sgp)),
      ~ !is.na(.x)
    )
  )

if (nrow(sgp_base) == 0) {
  stop(
    "No hay registros completos para los cuatro componentes del SGP.",
    call. = FALSE
  )
}

# 3. Transformar a formato largo y sumar por año y categoría
sgp_larga <- sgp_base %>%
  select(
    ano, categoria,
    all_of(unname(componentes_sgp))
  ) %>%
  pivot_longer(
    cols = all_of(unname(componentes_sgp)),
    names_to = "variable",
    values_to = "monto"
  ) %>%
  mutate(
    componente = names(componentes_sgp)[
      match(variable, unname(componentes_sgp))
    ]
  ) %>%
  group_by(ano, categoria, componente) %>%
  summarise(
    monto = sum(monto),
    .groups = "drop"
  )

# 4. Calcular las participaciones anuales
composicion_anual_sgp <- sgp_larga %>%
  group_by(ano, categoria) %>%
  mutate(
    total_componentes = sum(monto)
  ) %>%
  filter(total_componentes > 0) %>%
  mutate(
    participacion = monto / total_componentes
  ) %>%
  ungroup()

# 5. Promediar las participaciones y calcular el centro de cada segmento
composicion_promedio_sgp <- composicion_anual_sgp %>%
  group_by(categoria, componente) %>%
  summarise(
    participacion = mean(participacion),
    anios_disponibles = n_distinct(ano),
    .groups = "drop"
  ) %>%
  mutate(
    categoria = factor(
      categoria,
      levels = categorias_617
    ),
    componente = factor(
      componente,
      levels = names(componentes_sgp)
    ),
    fila = match(
      as.character(categoria),
      rev(categorias_617)
    ),
    etiqueta = scales::percent(
      participacion,
      accuracy = 0.1,
      decimal.mark = ","
    ),
    color_etiqueta = if_else(
      componente %in% c("Educación", "Salud"),
      "#FFFFFF",
      "#172B3E"
    )
  ) %>%
  arrange(categoria, componente) %>%
  group_by(categoria) %>%
  mutate(
    fin = cumsum(participacion),
    inicio = fin - participacion,
    centro = inicio + participacion / 2
  ) %>%
  ungroup()

# Tabla con los porcentajes y los años disponibles
tabla_porcentajes_sgp <- composicion_promedio_sgp %>%
  select(
    categoria,
    anios_disponibles,
    componente,
    etiqueta
  ) %>%
  pivot_wider(
    names_from = componente,
    values_from = etiqueta
  ) %>%
  arrange(categoria)

print(tabla_porcentajes_sgp, n = Inf, width = Inf)

# 6. Graficar con los porcentajes centrados en cada segmento
grafico_composicion_sgp_categoria <- ggplot(composicion_promedio_sgp) +
  geom_rect(
    data = filter(composicion_promedio_sgp, participacion > 0),
    aes(
      xmin = inicio,
      xmax = fin,
      ymin = fila - 0.36,
      ymax = fila + 0.36,
      fill = componente
    ),
    colour = "white",
    linewidth = 0.25
  ) +
  geom_text(
    data = filter(composicion_promedio_sgp, participacion > 0),
    aes(
      x = centro,
      y = fila,
      label = etiqueta,
      colour = color_etiqueta
    ),
    size = 3.1,
    fontface = "bold",
    show.legend = FALSE,
    family = "sans"
  ) +
  scale_colour_identity() +
  scale_fill_manual(
    values = colores_sgp,
    breaks = names(componentes_sgp),
    drop = FALSE
  ) +
  scale_x_continuous(
    breaks = seq(0, 1, by = 0.25),
    labels = scales::label_percent(accuracy = 1),
    expand = expansion(mult = c(0, 0.005))
  ) +
  scale_y_continuous(
    breaks = seq_along(categorias_617),
    labels = rev(categorias_617),
    limits = c(0.5, length(categorias_617) + 0.5),
    expand = expansion(mult = 0)
  ) +
  guides(
    fill = guide_legend(
      ncol = 2,
      byrow = TRUE
    )
  ) +
  labs(
    x = "Participación promedio",
    y = "Categoría municipal",
    fill = NULL,
    caption = paste(
      "Fuente: Panel de Buen Gobierno del CEDE. Cálculos propios.",
      "Nota: Categorías de la Ley 617 de 2000, 2003–2010. Se suman los recursos del SGP por componente, año y categoría",
      "municipal y se promedian sus participaciones anuales.",
      sep = "\n"
    )
  ) +
  tema_tesis

# Exportar y previsualizar
guardar_figura(
  filename = file.path(
    figures,
    "composicion_promedio_sgp_categoria_617_2003_2010.png"
  ),
  plot = grafico_composicion_sgp_categoria,
  width = 12,
  height = 6.5,
  dpi = 300
)

# 3.11. Evolución y composición del SGP municipal, 2002–2023

# 1. Preparar los componentes en millones de pesos de 2023
colores_sgp <- paleta_sgp

componentes_sgp <- c(
  "educacion", "salud", "agua", "proposito_general", "asignaciones_especiales"
)

sgp_municipal <- base %>%
  filter(between(ano, 2002, 2023), !is.na(codmpio),
         !is.na(sgp_total_real2023)) %>%
  transmute(
    codmpio,
    ano,
    total_reportado = sgp_total_real2023,
    educacion = sgp_educaciontot_real2023,
    salud = sgp_saludtot_real2023,
    agua = if_else(
      ano <= 2007, sgp_propgeneral_ap_real2023, sgp_agua_real2023
    ),
    proposito_general = if_else(
      ano <= 2007,
      sgp_propgeneraltot_real2023 - sgp_propgeneral_ap_real2023,
      sgp_propgeneraltot_real2023
    ),
    asignaciones_especiales = rowSums(
      pick(
        sgp_alimescolar_real2023,
        sgp_riberenos_real2023,
        sgp_resgindigena_real2023,
        sgp_fp_real2023,
        sgp_pinfancia_real2023
      )
    )
  )

# 2. Sumar los montos anuales y convertir de millones a billones
sgp_anual <- sgp_municipal %>%
  drop_na(all_of(componentes_sgp)) %>%
  group_by(ano) %>%
  summarise(
    municipios_grafico = n_distinct(codmpio),
    across(all_of(c(componentes_sgp, "total_reportado")), ~ sum(.x) / 1e6),
    .groups = "drop"
  )

# 3. Revisar cobertura y conciliar los componentes con el total
conciliacion_sgp <- tibble(ano = 2002:2023) %>%
  left_join(
    sgp_municipal %>%
      group_by(ano) %>%
      summarise(municipios_con_total = n_distinct(codmpio), .groups = "drop"),
    by = "ano"
  ) %>%
  left_join(sgp_anual, by = "ano") %>%
  mutate(
    municipios_con_total = coalesce(municipios_con_total, 0L),
    municipios_grafico = coalesce(municipios_grafico, 0L),
    municipios_excluidos = municipios_con_total - municipios_grafico,
    suma_componentes = rowSums(pick(all_of(componentes_sgp))),
    diferencia_billones = total_reportado - suma_componentes,
    diferencia_pct = if_else(
      total_reportado > 0,
      100 * diferencia_billones / total_reportado,
      NA_real_
    )
  ) %>%
  select(
    ano, municipios_con_total, municipios_grafico, municipios_excluidos,
    total_reportado, suma_componentes, diferencia_billones, diferencia_pct
  )

print(conciliacion_sgp, n = Inf, width = Inf)

# 4. Graficar la composición anual del SGP
sgp_grafico <- sgp_anual %>%
  pivot_longer(
    cols = all_of(componentes_sgp),
    names_to = "componente",
    values_to = "billones"
  ) %>%
  mutate(
    componente = factor(
      componente,
      levels = componentes_sgp,
      labels = names(colores_sgp)
    )
  )

grafico_composicion_sgp_anual <- ggplot(
  sgp_grafico,
  aes(x = ano, y = billones, fill = componente)
) +
  geom_col(width = 0.78, position = position_stack(reverse = TRUE)) +
  geom_point(
    data = sgp_anual,
    aes(x = ano, y = total_reportado),
    inherit.aes = FALSE,
    colour = "#202020",
    size = 1.7
  ) +
  scale_fill_manual(values = colores_sgp) +
  scale_x_continuous(
    breaks = seq(2002, 2023, by = 3),
    limits = c(2001.5, 2023.5),
    expand = expansion(mult = 0)
  ) +
  scale_y_continuous(
    labels = scales::label_number(decimal.mark = ",", big.mark = "."),
    expand = expansion(mult = c(0, 0.06))
  ) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(
    x = NULL,
    y = "Billones de pesos de 2023",
    fill = NULL,
    caption = paste(
      "Fuente: DNP, Panel de Buen Gobierno del CEDE. Cálculos propios.",
      "Nota: Los puntos muestran el total reportado para los municipios con datos completos en cada año.",
      sep = "\n"
    )
  ) +
  tema_tesis

# Exportar y previsualizar
guardar_figura(
  filename = file.path(figures, "composicion_sgp_municipal_2002_2023.png"),
  plot = grafico_composicion_sgp_anual,
  width = 11,
  height = 6,
  dpi = 300
)

# Alias original del gráfico anual (compatibilidad con otros scripts).
grafico_composicion_sgp <- grafico_composicion_sgp_anual

# 3.12. Correlación anual de Pearson entre SGP y desembolsos, 2002–2023

# 1. Verificar las variables
variables_correlacion <- c(
  "codmpio",
  "ano",
  "sgp_total_real2023",
  "finan_credito_desemb_real2023"
)

faltantes <- setdiff(variables_correlacion, names(base))

if (length(faltantes) > 0) {
  stop(
    paste(
      "Faltan estas variables:",
      paste(faltantes, collapse = ", ")
    ),
    call. = FALSE
  )
}

# 2. Seleccionar el período y las variables
base_correlacion <- base %>%
  filter(
    between(ano, 2002, 2023),
    !is.na(codmpio)
  ) %>%
  select(all_of(variables_correlacion))

# Evitar que municipios-año duplicados alteren el cálculo
duplicados_correlacion <- base_correlacion %>%
  count(codmpio, ano, name = "registros") %>%
  filter(registros > 1)

if (nrow(duplicados_correlacion) > 0) {
  print(duplicados_correlacion, n = Inf)
  
  stop(
    "Hay municipios-año duplicados. Revísalos antes de calcular la correlación.",
    call. = FALSE
  )
}

# Conservar pares válidos; los ceros sí se incluyen
base_correlacion <- base_correlacion %>%
  filter(
    is.finite(sgp_total_real2023),
    is.finite(finan_credito_desemb_real2023)
  )

# 3. Calcular la correlación de Pearson entre municipios en cada año
correlacion_anual_sgp <- base_correlacion %>%
  group_by(ano) %>%
  summarise(
    municipios = n_distinct(codmpio),
    
    correlacion = if (
      n() >= 3 &&
      sd(sgp_total_real2023) > 0 &&
      sd(finan_credito_desemb_real2023) > 0
    ) {
      cor(
        sgp_total_real2023,
        finan_credito_desemb_real2023,
        method = "pearson"
      )
    } else {
      NA_real_
    },
    
    .groups = "drop"
  ) %>%
  complete(
    ano = 2002:2023,
    fill = list(municipios = 0L)
  ) %>%
  arrange(ano) %>%
  # Separar la línea cuando un año no tiene correlación calculable
  mutate(
    tramo = cumsum(is.na(correlacion)),
    etiqueta = scales::number(
      correlacion,
      accuracy = 0.01,
      decimal.mark = ","
    )
  )

# Tabla para revisar resultados y cobertura
print(
  correlacion_anual_sgp %>%
    select(ano, municipios, correlacion),
  n = Inf,
  width = Inf
)

datos_grafico_cor <- correlacion_anual_sgp %>%
  filter(!is.na(correlacion))

if (nrow(datos_grafico_cor) == 0) {
  stop(
    "No hay años con información suficiente para calcular la correlación.",
    call. = FALSE
  )
}

anios_sin_correlacion <- correlacion_anual_sgp %>%
  filter(is.na(correlacion)) %>%
  pull(ano)

nota_cobertura <- if (length(anios_sin_correlacion) > 0) {
  paste0(
    "Sin correlación calculable: ",
    paste(anios_sin_correlacion, collapse = ", "),
    "."
  )
} else {
  NULL
}

# 4. Graficar la evolución de la correlación
grafico_correlacion_sgp <- ggplot(
  datos_grafico_cor,
  aes(x = ano, y = correlacion)
) +
  # Línea de referencia estadística: correlación igual a cero (no es una grilla).
  geom_hline(
    yintercept = 0,
    colour = "#7E8E9F",
    linetype = "dashed",
    linewidth = 0.5
  ) +
  geom_line(
    aes(group = tramo),
    colour = paleta_tesis[["azul"]],
    linewidth = 0.9
  ) +
  geom_point(
    colour = paleta_tesis[["azul"]],
    size = 2.5
  ) +
  geom_text(
    aes(
      label = etiqueta,
      vjust = if_else(correlacion >= 0, -0.9, 1.8)
    ),
    size = 3,
    colour = "#172B3E",
    show.legend = FALSE,
    family = "sans"
  ) +
  scale_x_continuous(
    breaks = seq(2002, 2023, by = 3),
    minor_breaks = NULL,
    expand = expansion(mult = c(0.025, 0.025))
  ) +
  scale_y_continuous(
    breaks = seq(-1, 1, by = 0.10),
    labels = scales::label_number(
      accuracy = 0.01,
      decimal.mark = ","
    ),
    limits = c(if (any(datos_grafico_cor$correlacion < 0)) -1 else 0, 1),
    expand = expansion(mult = c(0, 0.05))
  ) +
  labs(
    x = NULL,
    y = "Coeficiente de correlación",
    caption = paste(
      c(
        "Fuente: Panel de Buen Gobierno del CEDE. Cálculos propios.",
        "Nota: Correlación anual de Pearson entre municipios (2002–2023), con montos en pesos constantes de 2023.",
        nota_cobertura
      ),
      collapse = "\n"
    )
  ) +
  tema_tesis

# Exportar y previsualizar
guardar_figura(
  filename = file.path(
    figures,
    "correlacion_anual_sgp_desembolsos_2002_2023.png"
  ),
  plot = grafico_correlacion_sgp,
  width = 13,
  height = 6.5,
  dpi = 300
)
