################ MODELOS ECONOMÉTRICOS ################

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
  "fixest",
  "MatchIt",
  "modelsummary",
  "ggplot2"
)

paquetes_faltantes <- setdiff(paquetes, rownames(installed.packages()))

if (length(paquetes_faltantes) > 0) {
  install.packages(
    paquetes_faltantes,
    repos = "https://cloud.r-project.org"
  )
}

# usa maps a través de ggplot2::map_data().
invisible(
  lapply(setdiff(paquetes, "maps"), library, character.only = TRUE)
)

# RUTAS
root <- here::here() # Función here sirve para buscar la raíz de proyecto

data <- here::here("data", "raw")

processed <- here::here("data", "processed")

figures <- here::here("output", "figures")

tables <- here::here("output", "tables")

# 1. Cargar la misma base de 03_descriptives
base <- readRDS(here::here("data", "processed", "base.rds"))

################ BLOQUE 0. PREPARACIÓN DE LA BASE ################

# 1. Preparar el panel
datos <- base %>%
  filter(
    between(ano, 2002, 2023),
    !is.na(codmpio),
    is.finite(pobl_tot),
    pobl_tot > 0
  ) %>%
  mutate(
    uso_pp = dummy_credito * 100,
    log_poblacion = log(pobl_tot),
    funcionamiento_pc = g_func_real2023 * 1e6 / pobl_tot,
    intereses_pc = g_int_deudap_real2023 * 1e6 / pobl_tot,
    inversion_pc = inv_total_real2023 * 1e6 / pobl_tot,
    sgp_pg_pc = sgp_propgeneraltot_real2023 * 1e6 / pobl_tot
  )

# 3. Verificar la estructura del panel
stopifnot(!anyDuplicated(datos[c("codmpio", "ano")]))

# 4. Conservar el panel sin exigir todos los controles
panel_fe <- datos

panel_fe %>%
  summarise(
    observaciones = n(),
    municipios = n_distinct(codmpio),
    anio_inicial = min(ano),
    anio_final = max(ano)
  )

################ BLOQUE 1. REGRESIÓN DISCONTINUA ################

# 1. Parámetros del modelo
umbral <- 25000
ventana <- 5000

# 2. Seleccionar municipios cercanos al umbral
panel_rd <- datos %>%
  filter(
    between(ano, 2008, 2023),
    abs(pobl_tot - umbral) < ventana
  ) %>%
  mutate(
    xi = pobl_tot - umbral,
    di = as.integer(pobl_tot < umbral)
  )

# 3. Modelo de uso del crédito
rd_uso <- feols(
  uso_pp ~ di * xi | ano,
  data = panel_rd,
  vcov = ~codmpio
)

# 4. Modelo de desembolsos por habitante
rd_desembolsos <- feols(
  desembolsos_pc_real2023 ~ di * xi | ano,
  data = panel_rd,
  vcov = ~codmpio
)

# 5. Modelo de recaudo tributario por habitante
rd_recaudo <- feols(
  recaudo_tributario_pc_real2023 ~ di * xi | ano,
  data = panel_rd,
  vcov = ~codmpio
)

# 6. Verificar la discontinuidad en las transferencias
rd_sgp_pg <- feols(
  sgp_pg_pc ~ di * xi | ano,
  data = panel_rd,
  vcov = ~codmpio
)

# 7. Revisar resultados
etable(rd_uso, rd_desembolsos, rd_recaudo)

summary(rd_sgp_pg)

################ BLOQUE 2. PSM-DID ################

# 1. Características municipales anteriores a la reforma
base_psm <- datos %>%
  filter(
    ano == 2005,
    abs(pobl_tot - umbral) < ventana
  ) %>%
  transmute(
    codmpio,
    tratado = as.integer(pobl_tot < umbral),
    distancia = abs(pobl_tot - umbral),
    nbi,
    indrural,
    sgp_pc_real2023,
    recaudo_tributario_pc_real2023
  ) %>%
  filter(
    if_all(
      c(nbi, indrural, sgp_pc_real2023,
        recaudo_tributario_pc_real2023),
      is.finite
    )
  )

# 2. Emparejamiento por puntaje de propensión
psm <- matchit(
  tratado ~ nbi + indrural + distancia +
    sgp_pc_real2023 + recaudo_tributario_pc_real2023,
  data = base_psm,
  method = "nearest",
  distance = "glm",
  link = "linear.logit",
  discard = "both",
  replace = FALSE,
  caliper = 0.2,
  ratio = 1
)

# 3. Revisar el balance del emparejamiento
summary(psm)

# 4. Recuperar los municipios emparejados
emparejados <- match.data(psm) %>%
  select(codmpio, tratado, weights, subclass)

# 5. Construir el panel antes y después de la reforma
panel_did <- datos %>%
  inner_join(emparejados, by = "codmpio") %>%
  filter(
    between(ano, 2002, 2023),
    ano != 2007
  ) %>%
  mutate(
    post = as.integer(ano >= 2008),
    did = tratado * post
  )

# 6. Modelo de uso del crédito
did_uso <- feols(
  uso_pp ~ did | codmpio + ano,
  data = panel_did,
  weights = ~weights,
  vcov = ~subclass
)

# 7. Modelo de desembolsos por habitante
did_desembolsos <- feols(
  desembolsos_pc_real2023 ~ did | codmpio + ano,
  data = panel_did,
  weights = ~weights,
  vcov = ~subclass
)

# 8. Modelo de recaudo tributario por habitante
did_recaudo <- feols(
  recaudo_tributario_pc_real2023 ~ did | codmpio + ano,
  data = panel_did,
  weights = ~weights,
  vcov = ~subclass
)

# 9. Verificar el cambio diferencial en las transferencias
did_sgp_pg <- feols(
  sgp_pg_pc ~ did | codmpio + ano,
  data = panel_did,
  weights = ~weights,
  vcov = ~subclass
)

# 10. Revisar resultados
etable(did_uso, did_desembolsos, did_recaudo)

summary(did_sgp_pg)

################ BLOQUE 3. CONTROLES PREDETERMINADOS ################

controles_2005 <- datos %>%
  filter(ano == 2005) %>%
  transmute(
    codmpio,
    nbi_2005 = nbi,
    rural_2005 = indrural,
    sgp_2005 = sgp_pc_real2023,
    recaudo_2005 = recaudo_tributario_pc_real2023,
    distancia_2005 = abs(pobl_tot - umbral)
  ) %>%
  filter(
    if_all(
      c(nbi_2005, rural_2005, sgp_2005,
        recaudo_2005, distancia_2005),
      is.finite
    )
  )

# Muestra comparable para RDD
rd_est <- panel_rd %>%
  inner_join(controles_2005, by = "codmpio")

# Muestra DiD sin emparejamiento
did_sin_psm <- datos %>%
  inner_join(
    base_psm %>% select(codmpio, tratado),
    by = "codmpio"
  ) %>%
  inner_join(controles_2005, by = "codmpio") %>%
  filter(ano != 2007) %>%
  mutate(
    post = as.integer(ano >= 2008),
    did = tratado * post
  )

# Muestra DiD con emparejamiento
did_con_psm <- panel_did %>%
  inner_join(controles_2005, by = "codmpio")

# Revisar tamaño de las muestras
n_distinct(rd_est$codmpio)
n_distinct(did_sin_psm$codmpio)
n_distinct(did_con_psm$codmpio)

################ BLOQUE 4. ESPECIFICACIONES RDD ################

# 1. Sin controles y sin efectos fijos
rd1 <- feols(
  c(sgp_pg_pc, uso_pp, desembolsos_pc_real2023,
    recaudo_tributario_pc_real2023) ~ di * xi,
  data = rd_est,
  vcov = ~codmpio
)

# 2. Sin controles y con efectos fijos de año
rd2 <- feols(
  c(sgp_pg_pc, uso_pp, desembolsos_pc_real2023,
    recaudo_tributario_pc_real2023) ~ di * xi | ano,
  data = rd_est,
  vcov = ~codmpio
)

# 3. Con controles y sin efectos fijos
rd3 <- feols(
  c(sgp_pg_pc, uso_pp, desembolsos_pc_real2023,
    recaudo_tributario_pc_real2023) ~ di * xi +
    nbi_2005 + rural_2005 + sgp_2005 + recaudo_2005,
  data = rd_est,
  vcov = ~codmpio
)

# 4. Con controles y efectos fijos de año
rd4 <- feols(
  c(sgp_pg_pc, uso_pp, desembolsos_pc_real2023,
    recaudo_tributario_pc_real2023) ~ di * xi +
    nbi_2005 + rural_2005 + sgp_2005 + recaudo_2005 |
    ano,
  data = rd_est,
  vcov = ~codmpio
)

# Revisar resultados
etable(rd1)
etable(rd2)
etable(rd3)
etable(rd4)

################ BLOQUE 5. DID SIN PSM ################

# 1. Sin controles y sin efectos fijos
did1 <- feols(
  c(sgp_pg_pc, uso_pp, desembolsos_pc_real2023,
    recaudo_tributario_pc_real2023) ~ tratado + post + did,
  data = did_sin_psm,
  vcov = ~codmpio
)

# 2. Sin controles y con efectos fijos
did2 <- feols(
  c(sgp_pg_pc, uso_pp, desembolsos_pc_real2023,
    recaudo_tributario_pc_real2023) ~ did |
    codmpio + ano,
  data = did_sin_psm,
  vcov = ~codmpio
)

# 3. Con controles y sin efectos fijos
did3 <- feols(
  c(sgp_pg_pc, uso_pp, desembolsos_pc_real2023,
    recaudo_tributario_pc_real2023) ~ tratado + did +
    post * (nbi_2005 + rural_2005 + sgp_2005 +
              recaudo_2005 + distancia_2005),
  data = did_sin_psm,
  vcov = ~codmpio
)

# 4. Con controles y efectos fijos
did4 <- feols(
  c(sgp_pg_pc, uso_pp, desembolsos_pc_real2023,
    recaudo_tributario_pc_real2023) ~ did +
    post:(nbi_2005 + rural_2005 + sgp_2005 +
            recaudo_2005 + distancia_2005) |
    codmpio + ano,
  data = did_sin_psm,
  vcov = ~codmpio
)

# Revisar resultados
etable(did1)
etable(did2)
etable(did3)
etable(did4)

################ BLOQUE 6. DID CON PSM ################

# 1. Sin controles adicionales y sin efectos fijos
psm1 <- feols(
  c(sgp_pg_pc, uso_pp, desembolsos_pc_real2023,
    recaudo_tributario_pc_real2023) ~ tratado + post + did,
  data = did_con_psm,
  weights = ~weights,
  vcov = ~subclass
)

# 2. Sin controles adicionales y con efectos fijos
psm2 <- feols(
  c(sgp_pg_pc, uso_pp, desembolsos_pc_real2023,
    recaudo_tributario_pc_real2023) ~ did |
    codmpio + ano,
  data = did_con_psm,
  weights = ~weights,
  vcov = ~subclass
)

# 3. Con controles adicionales y sin efectos fijos
psm3 <- feols(
  c(sgp_pg_pc, uso_pp, desembolsos_pc_real2023,
    recaudo_tributario_pc_real2023) ~ tratado + did +
    post * (nbi_2005 + rural_2005 + sgp_2005 +
              recaudo_2005 + distancia_2005),
  data = did_con_psm,
  weights = ~weights,
  vcov = ~subclass
)

# 4. Con controles adicionales y efectos fijos
psm4 <- feols(
  c(sgp_pg_pc, uso_pp, desembolsos_pc_real2023,
    recaudo_tributario_pc_real2023) ~ did +
    post:(nbi_2005 + rural_2005 + sgp_2005 +
            recaudo_2005 + distancia_2005) |
    codmpio + ano,
  data = did_con_psm,
  weights = ~weights,
  vcov = ~subclass
)

# Revisar resultados
etable(psm1)
etable(psm2)
etable(psm3)
etable(psm4)

################ BLOQUE 7. TENDENCIAS PARALELAS ################
# 1. Preparar datos
datos_graficos <- datos_eventos %>%
  mutate(
    tiempo_relativo = ano - 2008,
    metodologia = case_when(
      metodologia %in% c("Sin PSM", "DiD sin PSM") ~ "DiD sin PSM",
      metodologia %in% c("Con PSM", "DiD con PSM") ~ "DiD con PSM"
    )
  )

# 2. Definir variables y etiquetas
variables <- c(
  "SGP de propósito general",
  "Uso del crédito",
  "Desembolsos per cápita",
  "Recaudo per cápita"
)

etiquetas <- c(
  "SGP por habitante (pesos de 2023)",
  "Uso del crédito (p.p.)",
  "Desembolsos por habitante (pesos de 2023)",
  "Recaudo por habitante (pesos de 2023)"
)

archivos <- c(
  "event_study_sgp",
  "event_study_uso_credito",
  "event_study_desembolsos",
  "event_study_recaudo"
)

# 3. Formato gráfico del taller
dibujar_evento <- function(df, etiqueta, metodo, limites_y, ventana) {
  
  par(
    mar = c(4.5, 5.5, 2.5, 1.5),
    mgp = c(2.8, 0.7, 0),
    tcl = -0.25,
    bg = "white",
    family = "sans"
  )
  
  color <- "#19576B"
  
  marcas_x <- seq(ventana[1], ventana[2], by = 2)
  marcas_y <- pretty(limites_y, n = 5)
  
  # Crear panel vacío
  plot(
    df$tiempo_relativo,
    df$estimate,
    type = "n",
    xlim = ventana + c(-0.4, 0.4),
    ylim = limites_y,
    axes = FALSE,
    xlab = "Años relativos al tratamiento (referencia: 2006)",
    ylab = etiqueta,
    main = metodo,
    cex.main = 1,
    cex.lab = 0.9
  )
  
  # Cuadrícula punteada
  abline(
    v = marcas_x,
    h = marcas_y,
    col = "grey85",
    lty = 3,
    lwd = 0.8
  )
  
  # Línea horizontal de efecto nulo
  abline(h = 0, col = "black", lwd = 0.8)
  
  # Inicio del tratamiento
  abline(v = 0, col = "black", lty = 2, lwd = 0.8)
  
  # Intervalos de confianza
  segmentos <- df %>%
    filter(
      is.finite(conf.low),
      is.finite(conf.high),
      conf.high > conf.low
    )
  
  arrows(
    x0 = segmentos$tiempo_relativo,
    y0 = segmentos$conf.low,
    x1 = segmentos$tiempo_relativo,
    y1 = segmentos$conf.high,
    code = 3,
    angle = 90,
    length = 0.025,
    col = color,
    lwd = 0.7,
    lty = 2
  )
  
  # Puntos estimados
  points(
    df$tiempo_relativo,
    df$estimate,
    pch = 16,
    col = color,
    cex = 0.65
  )
  
  # Eje horizontal
  axis(
    side = 1,
    at = marcas_x,
    cex.axis = 0.8
  )
  
  # Eje vertical
  axis(
    side = 2,
    at = marcas_y,
    labels = format(
      marcas_y,
      big.mark = ".",
      decimal.mark = ",",
      scientific = FALSE,
      trim = TRUE
    ),
    las = 1,
    cex.axis = 0.8
  )
  
  # Marco rectangular
  box(col = "grey25", lwd = 0.8)
}

# 4. Crear gráficos por variable y metodología
for (i in seq_along(variables)) {
  
  for (ventana in list(c(-6, 6), c(-6, 15))) {
    
    datos_variable <- datos_graficos %>%
      filter(
        variable == variables[i],
        between(tiempo_relativo, ventana[1], ventana[2])
      )
    
    # Misma escala vertical para ambas metodologías
    limites_y <- range(
      pretty(
        range(
          c(
            0,
            datos_variable$conf.low,
            datos_variable$conf.high
          ),
          na.rm = TRUE
        )
      )
    )
    
    for (metodo in c("DiD sin PSM", "DiD con PSM")) {
      
      df <- datos_variable %>%
        filter(metodologia == metodo)
      
      sufijo <- ifelse(
        metodo == "DiD sin PSM",
        "_sin_psm",
        "_con_psm"
      )
      
      periodo <- ifelse(
        ventana[2] == 15,
        "_completo",
        ""
      )
      
      nombre <- paste0(archivos[i], sufijo, periodo)
      
      # Visualizar
      dibujar_evento(
        df, etiquetas[i], metodo, limites_y, ventana
      )
      
      # Exportar PNG
      withr::with_png(
        file.path(figures, paste0(nombre, ".png")),
        dibujar_evento(
          df, etiquetas[i], metodo, limites_y, ventana
        ),
        width = 6.5,
        height = 4.5,
        units = "in",
        res = 300
      )
      
      # Exportar PDF
      withr::with_pdf(
        file.path(figures, paste0(nombre, ".pdf")),
        dibujar_evento(
          df, etiquetas[i], metodo, limites_y, ventana
        ),
        width = 6.5,
        height = 4.5
      )
    }
  }
}


################ BLOQUE 8. TABLAS DE RESULTADOS ################

# 1. Encabezados de las variables dependientes
columnas <- c(
  "SGP propósito general",
  "Uso del crédito (p.p.)",
  "Desembolsos per cápita",
  "Recaudo per cápita"
)

# Asignar encabezados a cada conjunto de modelos
nombrar <- function(modelo) {
  setNames(as.list(modelo), columnas)
}

# 2. Organizar los resultados del RDD
resultados_rd <- list(
  "Modelo 1. Sin controles, sin EF" = nombrar(rd1),
  "Modelo 2. Sin controles, con EF" = nombrar(rd2),
  "Modelo 3. Con controles, sin EF" = nombrar(rd3),
  "Modelo 4. Con controles, con EF" = nombrar(rd4)
)

# 3. Organizar los resultados del DiD sin PSM
resultados_did <- list(
  "Modelo 1. Sin controles, sin EF" = nombrar(did1),
  "Modelo 2. Sin controles, con EF" = nombrar(did2),
  "Modelo 3. Con controles, sin EF" = nombrar(did3),
  "Modelo 4. Con controles, con EF" = nombrar(did4)
)

# 4. Organizar los resultados del DiD con PSM
resultados_psm <- list(
  "Modelo 1. Sin controles adicionales, sin EF" = nombrar(psm1),
  "Modelo 2. Sin controles adicionales, con EF" = nombrar(psm2),
  "Modelo 3. Con controles adicionales, sin EF" = nombrar(psm3),
  "Modelo 4. Con controles adicionales, con EF" = nombrar(psm4)
)

# 5. Comparar los modelos completos
resultados_comparativos <- list(
  "Panel A. RDD" = nombrar(rd4),
  "Panel B. DiD sin PSM" = nombrar(did4),
  "Panel C. DiD con PSM" = nombrar(psm4)
)

# 6. Formato común para todas las tablas
crear_tabla <- function(modelos) {
  
  modelsummary(
    modelos,
    shape = "rbind",
    output = "gt",
    
    coef_map = c(
      di = "Elegibilidad",
      did = "Elegibilidad × Posterior"
    ),
    
    statistic = "({std.error})",
    stars = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
    
    fmt = function(x) {
      formatC(
        x,
        format = "f",
        digits = 2,
        decimal.mark = ",",
        big.mark = "."
      )
    },
    
    gof_map = data.frame(
      raw = c(
        "nobs",
        "r.squared",
        "adj.r.squared"
      ),
      clean = c(
        "Observaciones",
        "R²",
        "R² ajustado"
      ),
      fmt = c(0, 4, 4)
    )
  ) %>%
    gt::tab_spanner(
      label = "Variables dependientes",
      columns = tidyselect::all_of(columnas)
    ) %>%
    gt::tab_options(
      table.font.names = "Times New Roman",
      table.font.size = gt::px(15),
      table.width = gt::px(1050),
      
      column_labels.font.weight = "bold",
      row_group.font.weight = "bold",
      
      data_row.padding = gt::px(3),
      
      table.border.top.color = "black",
      table.border.top.width = gt::px(2),
      column_labels.border.bottom.color = "black",
      row_group.border.top.color = "black",
      row_group.border.bottom.style = "none",
      
      table_body.hlines.style = "none",
      table_body.vlines.style = "none",
      
      table.border.bottom.color = "black",
      table.border.bottom.width = gt::px(2),
      
      source_notes.font.size = gt::px(12)
    ) %>%
    gt::tab_source_note(
      paste(
        "EF: efectos fijos de año en RDD;",
        "efectos fijos de municipio y año en DiD."
      )
    ) %>%
    gt::tab_source_note(
      paste(
        "Errores estándar agrupados por municipio",
        "en RDD y DiD sin PSM, y por par emparejado",
        "en PSM-DiD."
      )
    ) %>%
    gt::tab_source_note(
      "Variables monetarias en pesos constantes
      de 2023 por habitante."
    )
}

# 7. Crear las cuatro tablas
tabla_rd <- crear_tabla(resultados_rd)
tabla_did <- crear_tabla(resultados_did)
tabla_psm <- crear_tabla(resultados_psm)
tabla_comparativa <- crear_tabla(resultados_comparativos)

# 8. Visualizar
tabla_rd
tabla_did
tabla_psm
tabla_comparativa

# 9. Exportar
tablas_finales <- list(
  "resultados_RDD" = tabla_rd,
  "resultados_DiD_sin_PSM" = tabla_did,
  "resultados_DiD_con_PSM" = tabla_psm,
  "comparacion_metodologias" = tabla_comparativa
)

for (nombre in names(tablas_finales)) {
  
  gt::gtsave(
    tablas_finales[[nombre]],
    filename = paste0(nombre, ".png"),
    path = tables
  )
  
  gt::gtsave(
    tablas_finales[[nombre]],
    filename = paste0(nombre, ".tex"),
    path = tables
  )
  
  gt::gtsave(
    tablas_finales[[nombre]],
    filename = paste0(nombre, ".html"),
    path = tables
  )
}