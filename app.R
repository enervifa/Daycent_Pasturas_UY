# =============================================================================
# ViSimPasturas-Uruguay
# Biomasa de pasturas naturales simulada con DAYCENT por zona agroecológica
# Eliana Nervi Faggiani & Walter Baethgen - INIA, FPTA 358
# =============================================================================

library(shiny)
library(shinydashboard)
library(leaflet)
library(sf)
library(plotly)
library(DT)
library(dplyr)
library(tidyr)
library(readxl)
library(viridisLite)
library(RColorBrewer)

sf::sf_use_s2(FALSE)

# -----------------------------------------------------------------------------
# 1. Tablas de referencia
# -----------------------------------------------------------------------------

# Una fila por zona: código del mapa (REG_COD), clave en los datos y nombre
zonas <- tibble::tribble(
  ~REG_COD, ~clave,               ~nombre,
  1,        "Areniscas",          "Areniscas",
  2,        "BasaltoSuperficial", "Basalto Superficial",
  3,        "CristalinoCentro",   "Cristalino Centro",
  4,        "SedimentoSur",       "Sedimentos Sur",
  5,        "Litoral",            "Litoral",
  6,        "Llanensedeleste",    "Llanuras",
  7,        "Noreste",            "Noreste",
  8,        "Sierrasdeleste",     "Sierras del Este",
  9,        "BasaltoProfundo",    "Basalto Profundo",
  10,       "ColyLomdeE",         "Colinas y Lomadas del Este"
)
nombre_de <- setNames(zonas$nombre, zonas$clave)

meses_cod <- c("ENE", "FEB", "MAR", "ABR", "MAY", "JUN",
               "JUL", "AGO", "SET", "OCT", "NOV", "DIC")
meses_lab <- c("Ene", "Feb", "Mar", "Abr", "May", "Jun",
               "Jul", "Ago", "Sep", "Oct", "Nov", "Dic")
estaciones_cod <- c("OTONO", "INVIERNO", "PRIMAVERA", "VERANO")
estaciones_lab <- c("Otoño", "Invierno", "Primavera", "Verano")
estacion_meses <- c("mar-may", "jun-ago", "set-nov", "dic-feb")
col_estacion   <- c("#e8590c", "#1c7ed6", "#2b8a3e", "#f59f00")

anio_inicio <- 1917   # primer año usado en los percentiles (como en la versión original)

# Colores fijos para cada fuente de datos, iguales en todos los gráficos
col_fuente <- c(
  "DAYCENT (mediana)"  = "#1f77b4",
  "Observed"           = "#d6338a",
  "BERRETA FAO"        = "#e8590c",
  "BERRETA FAO_Negro"  = "#8c7a00",
  "BERRETA FAO_Rojo"   = "#2b8a3e"
)
etiqueta_fuente <- c(
  "Observed"          = "Observado",
  "BERRETA FAO"       = "Berretta (FAO)",
  "BERRETA FAO_Negro" = "Berretta (FAO) suelo negro",
  "BERRETA FAO_Rojo"  = "Berretta (FAO) suelo rojo"
)

# -----------------------------------------------------------------------------
# 2. Datos (se leen una sola vez al iniciar la app)
# -----------------------------------------------------------------------------

data_day <- read.csv("daycent_data.csv", stringsAsFactors = FALSE,
                     fileEncoding = "UTF-8-BOM") %>%
  filter(month %in% meses_cod, ZAgrEc %in% zonas$clave) %>%
  mutate(mesN = match(month, meses_cod))

# Biomasa por estación y año (diciembre se asigna al verano del año siguiente)
estacional_anual <- data_day %>%
  mutate(
    Year_adj = ifelse(mesN == 12, year + 1, year),
    Estacion = case_when(
      mesN %in% 3:5  ~ "OTONO",
      mesN %in% 6:8  ~ "INVIERNO",
      mesN %in% 9:11 ~ "PRIMAVERA",
      TRUE           ~ "VERANO"
    )
  ) %>%
  group_by(ZAgrEc, Year_adj, Estacion) %>%
  summarise(Total_MS = sum(MS.MES), n_meses = n(), .groups = "drop") %>%
  filter(n_meses == 3, !is.na(Total_MS), Year_adj >= anio_inicio)

# Producción anual = suma de las cuatro estaciones de cada año
anual <- estacional_anual %>%
  group_by(ZAgrEc, Year_adj) %>%
  summarise(Anual = sum(Total_MS), n_est = n(), .groups = "drop") %>%
  filter(n_est == 4)

mensual <- data_day %>% filter(year >= anio_inicio, !is.na(MS.MES))

anio_fin <- max(estacional_anual$Year_adj)
periodo  <- paste0(anio_inicio, "-", anio_fin)

# Percentiles estacionales de DAYCENT (archivo original de las autoras)
percentiles_est <- read.csv("percentiles_decenfeb.csv", fileEncoding = "UTF-8-BOM") %>%
  select(-any_of(c("X", "calculo"))) %>%
  mutate(Estacion_Num = match(Estacion, estaciones_cod))

observados <- read.csv("observed.csv", fileEncoding = "UTF-8-BOM") %>%
  mutate(Estacion_Num = match(Estacion, estaciones_cod))

coneat <- read_excel("overlay_stats_R.xlsx") %>%
  rename(promedio = average, mediana = median, desvio = `stand.dev.`)

# -----------------------------------------------------------------------------
# 3. Capas del mapa
# -----------------------------------------------------------------------------

regiones_sf <- read_sf("Agroecol por suelos", "ClaaseMapaVIs_proj") %>%
  st_make_valid() %>%
  st_transform(4326) %>%
  mutate(
    REG_COD     = suppressWarnings(as.numeric(REG_COD)),
    Clase_Mapa  = ifelse(Clase_Mapa == "Basalto Suprficial", "Basalto Superficial", Clase_Mapa),
    capa_id     = paste0("stu_", STU),
    nombre      = ifelse(is.na(REG_COD) | !REG_COD %in% zonas$REG_COD, Clase_Mapa,
                         zonas$nombre[match(REG_COD, zonas$REG_COD)]),
    tiene_datos = REG_COD %in% zonas$REG_COD
  )

secciones_sf <- read_sf("zonas_agroecologicas_latlon_SecPol", "zonas_agroecologicas_latlon") %>%
  st_make_valid() %>%
  st_simplify(dTolerance = 100, preserveTopology = TRUE) %>%
  st_transform(4326)

# Misma paleta que la versión original (gris + turbo), asignada por clase del mapa
clases <- sort(unique(regiones_sf$Clase_Mapa))
pal_regiones <- colorFactor(c("grey", turbo(10)), domain = clases)

etiquetas_mapa <- sprintf(
  "<strong>%s</strong><br/>%s<br/><span style='color:#666'>%s</span>",
  regiones_sf$nombre, regiones_sf$SUB_REG,
  ifelse(regiones_sf$tiene_datos, "Clic para ver resultados", "Sin simulaciones para esta zona")
) %>% lapply(htmltools::HTML)

# -----------------------------------------------------------------------------
# 4. Funciones de apoyo
# -----------------------------------------------------------------------------

fmt_kg <- function(x) format(round(x), big.mark = ".", decimal.mark = ",", trim = TRUE)

grafico_vacio <- function(msg) {
  plotly_empty(type = "scatter", mode = "markers") %>%
    layout(title = list(text = msg, font = list(size = 14, color = "#777"), y = 0.5),
           xaxis = list(visible = FALSE), yaxis = list(visible = FALSE)) %>%
    config(displayModeBar = FALSE)
}

config_plotly <- function(p, archivo) {
  p %>% config(
    displaylogo = FALSE,
    toImageButtonOptions = list(format = "png", filename = archivo, scale = 2),
    modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d")
  )
}

idioma_dt <- list(
  search = "Buscar:", lengthMenu = "Mostrar _MENU_ filas",
  info = "Filas _START_ a _END_ de _TOTAL_", infoEmpty = "Sin filas",
  infoFiltered = "(filtrado de _MAX_ filas)", zeroRecords = "No se encontraron datos",
  paginate = list(previous = "Anterior", `next` = "Siguiente")
)

# -----------------------------------------------------------------------------
# 5. Interfaz
# -----------------------------------------------------------------------------

header <- dashboardHeader(
  title = "ViSimPasturas Uruguay",
  titleWidth = 260
)

sidebar <- dashboardSidebar(
  width = 260,
  sidebarMenu(
    id = "menu",
    menuItem("Explorar por zona", tabName = "explorar", icon = icon("map")),
    menuItem("Tabla de datos", tabName = "tabla", icon = icon("table")),
    menuItem("Performance del modelo", tabName = "analisis", icon = icon("chart-line")),
    menuItem("Acerca de", tabName = "acerca", icon = icon("circle-info"))
  ),
  div(
    style = "padding: 15px; color: #b8c7ce; font-size: 12px;",
    selectInput("zona", "Zona agroecológica",
                choices = c("Elija una zona..." = "", setNames(zonas$clave, zonas$nombre)),
                selected = ""),
    p("También puede hacer clic en el mapa."),
    hr(style = "border-color:#4b646f"),
    p(paste0("Biomasa seca de pasturas naturales simulada con DAYCENT, ", periodo, ".")),
    p("INIA - Proyecto FPTA 358")
  )
)

css <- "
  .wrapper, .content-wrapper { background-color: #f4f6f9; }
  .main-header  { position: fixed; top: 0; width: 100%; }
  .main-sidebar { position: fixed; height: 100vh; overflow-y: auto; }
  .content-wrapper { padding-top: 50px; }
  @media (max-width: 767px) { .content-wrapper { padding-top: 100px; } }
  .zona-titulo { font-size: 22px; font-weight: 600; margin: 0 0 4px 0; }
  .zona-sub { color: #666; margin-bottom: 0; }
  .ayuda { background: #eef5fb; border-left: 4px solid #3c8dbc; padding: 10px 14px;
           margin-bottom: 15px; border-radius: 3px; }
  .small-box h3 { font-size: 26px; }
  .small-box p  { font-size: 14px; }
  .nav-tabs-custom > .tab-content { padding: 12px; }
  .nota { color: #777; font-size: 12px; margin-top: 6px; }
"

resultados_ui <- tagList(
  fluidRow(
    valueBoxOutput("vb_anual", width = 3),
    valueBoxOutput("vb_mejor", width = 3),
    valueBoxOutput("vb_critica", width = 3),
    valueBoxOutput("vb_seco", width = 3)
  ),
  fluidRow(
    tabBox(
      id = "pestanas_zona", width = 12,
      tabPanel(
        "Por estación",
        div(class = "ayuda",
            "La línea azul es la mediana simulada; las bandas muestran el rango donde cae la ",
            "biomasa la mitad de los años (25-75%) y 9 de cada 10 años (5-95%). ",
            "Las otras líneas son datos observados. Pase el mouse para ver los valores."),
        plotlyOutput("plot_estacional", height = 440),
        hr(),
        h4("Resumen por fuente de datos"),
        plotlyOutput("plot_resumen", height = 320),
        p(class = "nota", "Distribución de los percentiles simulados y de los valores observados de las ",
          "cuatro estaciones. La línea punteada marca el promedio.")
      ),
      tabPanel(
        "Por mes",
        div(class = "ayuda",
            paste0("Las cajas muestran la biomasa seca simulada de cada mes en todos los años (", periodo,
                   "); las líneas, sus percentiles. El punto azul es el promedio.")),
        plotlyOutput("plot_mensual", height = 520)
      ),
      tabPanel(
        "Planificación",
        fluidRow(
          column(
            4,
            div(class = "ayuda",
                "Elija con qué probabilidad quiere analizar los resultados para visualizar en la tabla
                 los valores simulados para la zona seleccionada",
                "Resultados alcanzados a una probabilidad más alta reflejan una planificación más conservadora. La tabla muestra la biomasa que se alcanza o supera en ese porcentaje de años. Cuanto más alto el porcentaje, más seguro es el valor, pero también más bajo."),
           # Elija en qué porcentaje de los años quiere tener asegurado el forraje. La tabla muestra la biomasa que se alcanza o supera en ese porcentaje de años. Cuanto más alto el porcentaje, más seguro es el valor, pero también más bajo.
            sliderInput("prob", "Probabilidad de alcanzar o superar el valor",
                        min = 50, max = 95, value = 75, step = 5, post = " %"),
            downloadButton("descargar_zona", "Descargar datos de la zona (CSV)")
          ),
          column(
            8,
            uiOutput("texto_plan"),
            tableOutput("tabla_plan"),
            p(class = "nota", paste0("Calculado con la biomasa simulada de cada estación en ", periodo,
                                     ". Verano incluye diciembre del año anterior."))
          )
        )
      )
    )
  )
)

tab_explorar <- tabItem(
  tabName = "explorar",
  fluidRow(
    column(
      width = 8,
      box(
        width = NULL, solidHeader = TRUE, status = "primary",
        title = "Biomasa de pasturas por zona agroecológica en Uruguay",
        leafletOutput("map", height = 480)
      )
    ),
    column(
      width = 4,
      box(width = NULL, status = "primary", uiOutput("panel_zona"))
    )
  ),
  conditionalPanel("input.zona !== ''", resultados_ui)
)

tab_tabla <- tabItem(
  tabName = "tabla",
  box(
    width = 12, status = "primary", solidHeader = TRUE,
    title = "Biomasa seca por estación (kg/ha)",
    div(class = "ayuda",
        "Valores simulados por DAYCENT para cada estación y año, y los valores observados de referencia. ",
        "Use los filtros de cada columna para buscar y haga clic en el encabezado para ordenar."),
    fluidRow(
      column(4, checkboxInput("tabla_todas", "Mostrar todas las zonas", value = FALSE)),
      column(8, div(style = "text-align:right; margin-top:5px;",
                    downloadButton("descargar_tabla", "Descargar CSV")))
    ),
    uiOutput("tabla_titulo"),
    DTOutput("tabla")
  )
)

tab_analisis <- tabItem(
  tabName = "analisis",
  div(class = "ayuda",
      "Comparación entre lo simulado por DAYCENT y los datos observados, para todas las zonas a la vez. ",
      "Haga doble clic en un elemento de la leyenda para ver solo esa categoría."),
  fluidRow(
    box(width = 6, status = "primary", title = "Simulado vs observado por estación",
        plotlyOutput("plot_validacion", height = 430),
        uiOutput("texto_validacion")),
    box(width = 6, status = "primary", title = "Biomasa seca por estación y zona",
        plotlyOutput("plot_estacion_zonas", height = 470))
  ),
  fluidRow(
    box(width = 12, status = "primary", title = paste("Biomasa seca mensual por zona,", periodo),
        plotlyOutput("plot_mensual_zonas", height = 450))
  ),
  fluidRow(
    box(width = 12, status = "primary",
        title = "Índice CONEAT por zona agroecológica",
        plotlyOutput("plot_coneat", height = 300),
        p(class = "nota",
          "Promedio, desvío estándar y mediana del índice CONEAT de cada zona, a partir de superponer ",
          "el mapa CONEAT con las zonas agroecológicas. En algunos casos el índice supera 100."))
  )
)

tab_acerca <- tabItem(
  tabName = "acerca",
  fluidRow(
    box(
      width = 8, status = "primary", solidHeader = TRUE, title = "Sobre esta herramienta",
      p("En Uruguay existe una buena experiencia en la aplicación de modelos de simulación dinámicos ",
        "(modelo Century) y de su versión más detallada a paso diario (modelo DAYCENT) para estudiar la ",
        "productividad de diferentes tipos de pasturas en diferentes tipos de suelos. Los modelos simulan ",
        "la dinámica de la materia orgánica y los nutrientes de los suelos y la productividad de pasturas, ",
        "cultivos anuales y árboles. Son particularmente sensibles a la capacidad de almacenamiento de agua ",
        "de los suelos, al tipo de pastura, a las condiciones climáticas y a la tecnología empleada."),
      p("Aquí se muestra la producción de pasturas naturales simulada por zona agroecológica, ",
        "comparada con datos observados recopilados en el informe de FAO elaborado por Berretta y otras fuentes."),
      h4("El modelo DAYCENT"),
      p("DAYCENT fue creado por William J. Parton (Colorado State University). Es la versión a paso diario ",
        "del modelo biogeoquímico CENTURY y simula los flujos de C y N entre la atmósfera, la vegetación y el ",
        "suelo. Considera el contenido de agua y la temperatura del suelo por capa, la producción vegetal y la ",
        "asignación de la producción primaria neta, y la descomposición de la hojarasca, entre otros procesos. ",
        "La producción vegetal es función del potencial genético, la fenología, la disponibilidad de nutrientes, ",
        "el estrés hídrico y térmico y la radiación solar."),
      p(a("Más información sobre DAYCENT", href = "https://www.quantitative-plant.org/model/DayCent",
          target = "_blank")),
      h4("Cómo leer los percentiles"),
      p("Los percentiles resumen la variabilidad entre años. La mediana (percentil 50) es el valor que se ",
        "supera en la mitad de los años. El percentil 25 es un valor que se alcanza o supera en el 75% de los ",
        "años, y el percentil 10 en el 90% de los años. Planificar con un percentil bajo es una opción más ",
        "conservadora: hay más probabilidad de contar al menos con ese forraje."),
      p("La pestaña ", strong("Planificación"), " de cada zona calcula directamente cuánta biomasa se ",
        "alcanza o supera con la probabilidad que usted elija.")
    ),
    box(
      width = 4, status = "primary", title = "Créditos",
      p(strong("Autores:"), " Eliana Nervi Faggiani y Walter Baethgen."),
      p("Trabajo liderado por Walter Baethgen, IRI, Climate School, Columbia University, New York."),
      p("Instituto Nacional de Investigación Agropecuaria (INIA), Proyecto FPTA 358, Montevideo, Uruguay."),
      p(class = "nota", paste0("Período simulado usado en los resúmenes: ", periodo, "."))
    )
  )
)

ui <- dashboardPage(
  header, sidebar,
  dashboardBody(
    tags$head(tags$style(HTML(css))),
    tabItems(tab_explorar, tab_tabla, tab_analisis, tab_acerca)
  ),
  title = "ViSimPasturas Uruguay",
  skin = "blue"
)

# -----------------------------------------------------------------------------
# 6. Servidor
# -----------------------------------------------------------------------------

server <- function(input, output, session) {

  # ---- Zona seleccionada (mapa y lista quedan sincronizados) ----------------
  zona_sel <- reactive({
    if (is.null(input$zona) || input$zona == "") NULL else input$zona
  })
  zona_info <- reactive({
    req(zona_sel())
    zonas[zonas$clave == zona_sel(), ]
  })

  observeEvent(input$map_shape_click, {
    id <- input$map_shape_click$id
    if (is.null(id) || !startsWith(id, "stu_")) return()
    fila <- regiones_sf[regiones_sf$capa_id == id, ]
    if (nrow(fila) == 0) return()
    if (!fila$tiene_datos) {
      showNotification(paste0(fila$nombre, ": no hay simulaciones para esta zona."),
                       type = "warning", duration = 4)
      return()
    }
    updateSelectInput(session, "zona", selected = zonas$clave[zonas$REG_COD == fila$REG_COD])
  })

  # ---- Mapa -----------------------------------------------------------------
  output$map <- renderLeaflet({
    leaflet(options = leafletOptions(minZoom = 5)) %>%
      addProviderTiles(providers$OpenStreetMap, group = "Calles (OSM)") %>%
      addProviderTiles(providers$Esri.WorldImagery, group = "Satélite") %>%
      addPolygons(
        data = secciones_sf, group = "Secciones policiales",
        fill = FALSE, weight = 1, color = "#555", opacity = 0.6
      ) %>%
      addPolygons(
        data = regiones_sf, group = "Zonas agroecológicas",
        layerId = ~capa_id,
        fillColor = ~pal_regiones(Clase_Mapa), fillOpacity = 0.55,
        weight = 1.5, color = "black", opacity = 1, dashArray = "3",
        label = etiquetas_mapa,
        labelOptions = labelOptions(textsize = "13px", direction = "auto"),
        highlightOptions = highlightOptions(weight = 4, color = "#333", dashArray = "",
                                            fillOpacity = 0.25, bringToFront = FALSE)
      ) %>%
      addLegend(
        pal = pal_regiones, values = clases, opacity = 0.8,
        title = "Zona agroecológica", position = "bottomright"
      ) %>%
      addLayersControl(
        baseGroups = c("Calles (OSM)", "Satélite"),
        overlayGroups = c("Zonas agroecológicas", "Secciones policiales"),
        position = "topright",
        options = layersControlOptions(collapsed = TRUE)
      ) %>%
      hideGroup("Secciones policiales") %>%
      addEasyButton(easyButton(
        icon = "fa-globe", title = "Ver todo Uruguay",
        onClick = JS("function(btn, map){ map.fitBounds([[-35.0,-58.5],[-30.0,-53.0]]); }")
      )) %>%
      fitBounds(-58.5, -35.0, -53.0, -30.0)
  })

  # Resalta y centra la zona elegida
  observe({
    clave <- zona_sel()
    proxy <- leafletProxy("map") %>% clearGroup("seleccion")
    if (is.null(clave)) return()
    cod <- zonas$REG_COD[zonas$clave == clave]
    sel <- regiones_sf[regiones_sf$REG_COD %in% cod, ]
    bb  <- st_bbox(sel)
    proxy %>%
      addPolylines(data = sel, group = "seleccion", color = "#ffeb3b", weight = 5, opacity = 1) %>%
      addPolylines(data = sel, group = "seleccion", color = "#000", weight = 1.5, opacity = 1) %>%
      flyToBounds(bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]])
  })

  # ---- Panel lateral de la zona ---------------------------------------------
  output$panel_zona <- renderUI({
    clave <- zona_sel()
    if (is.null(clave)) {
      return(tagList(
        h4(icon("hand-pointer"), " Para empezar"),
        p("Haga ", strong("clic en una zona del mapa"), " o elíjala en la lista de la izquierda."),
        p("Verá la biomasa seca de pasturas simulada por estación y por mes, comparada con datos ",
          "observados, y cuánto forraje esperar según la probabilidad que elija."),
        p(class = "nota", "Use el botón de capas (arriba a la derecha del mapa) para ver las secciones ",
          "policiales o una imagen satelital.")
      ))
    }
    info <- zona_info()
    subs <- regiones_sf %>% filter(REG_COD == info$REG_COD) %>% pull(SUB_REG) %>% unique()
    subs <- subs[!is.na(subs) & subs != ""]
    cn   <- coneat %>% filter(Clase_Mapa == clave)
    tagList(
      p(class = "zona-titulo", info$nombre),
      p(class = "zona-sub", "Zona agroecológica ", info$REG_COD),
      hr(),
      if (length(subs)) tagList(strong("Subregiones de suelos"), tags$ul(lapply(subs, tags$li))),
      if (nrow(cn)) p(strong("Índice CONEAT: "), cn$promedio, " promedio, ", cn$mediana, " mediana"),
      actionLink("limpiar", label = tagList(icon("xmark"), " Quitar selección"))
    )
  })
  observeEvent(input$limpiar, updateSelectInput(session, "zona", selected = ""))

  # ---- Resultados de la zona ------------------------------------------------

  datos_est <- reactive({
    req(zona_sel())
    estacional_anual %>% filter(ZAgrEc == zona_sel())
  })
  datos_anual <- reactive({
    req(zona_sel())
    anual %>% filter(ZAgrEc == zona_sel()) %>% pull(Anual)
  })
  medianas_est <- reactive({
    datos_est() %>% group_by(Estacion) %>% summarise(med = median(Total_MS), .groups = "drop")
  })

  # ---- Tarjetas de resumen --------------------------------------------------
  output$vb_anual <- renderValueBox({
    valueBox(paste(fmt_kg(median(datos_anual())), "kg/ha"), "Producción anual mediana",
             icon = icon("seedling"), color = "green")
  })
  output$vb_mejor <- renderValueBox({
    m <- medianas_est() %>% slice_max(med, n = 1)
    valueBox(estaciones_lab[match(m$Estacion, estaciones_cod)],
             paste0("Estación de mayor producción (", fmt_kg(m$med), " kg/ha)"),
             icon = icon("sun"), color = "yellow")
  })
  output$vb_critica <- renderValueBox({
    m <- medianas_est() %>% slice_min(med, n = 1)
    valueBox(estaciones_lab[match(m$Estacion, estaciones_cod)],
             paste0("Estación crítica (", fmt_kg(m$med), " kg/ha)"),
             icon = icon("snowflake"), color = "light-blue")
  })
  output$vb_seco <- renderValueBox({
    valueBox(paste(fmt_kg(quantile(datos_anual(), 0.1)), "kg/ha"),
             "Producción anual superada en 9 de cada 10 años",
             icon = icon("cloud-sun-rain"), color = "red")
  })

  # ---- Gráfico estacional ---------------------------------------------------
  output$plot_estacional <- renderPlotly({
    clave <- zona_sel(); req(clave)
    pr  <- percentiles_est %>% filter(ZAgrEc == clave) %>% arrange(Estacion_Num)
    obs <- observados %>% filter(ZAgrEc == clave)
    if (nrow(pr) == 0) return(grafico_vacio("Sin simulaciones para esta zona"))
    x <- pr$Estacion_Num
    hover <- sprintf(
      "<b>%s</b><br>Mediana: %s kg/ha<br>25-75%%: %s - %s<br>10-90%%: %s - %s<br>5-95%%: %s - %s",
      estaciones_lab[x], fmt_kg(pr$Perc_05), fmt_kg(pr$Perc_025), fmt_kg(pr$Perc_075),
      fmt_kg(pr$Perc_01), fmt_kg(pr$Perc_09), fmt_kg(pr$Perc_005), fmt_kg(pr$Perc_095))

    p <- plot_ly() %>%
      add_ribbons(x = x, ymin = pr$Perc_005, ymax = pr$Perc_095, name = "Simulado 5-95%",
                  fillcolor = "rgba(31,119,180,0.12)", line = list(width = 0), hoverinfo = "skip") %>%
      add_ribbons(x = x, ymin = pr$Perc_025, ymax = pr$Perc_075, name = "Simulado 25-75%",
                  fillcolor = "rgba(31,119,180,0.28)", line = list(width = 0), hoverinfo = "skip") %>%
      add_trace(x = x, y = pr$Perc_05, type = "scatter", mode = "lines+markers",
                name = "DAYCENT (mediana)", text = hover, hoverinfo = "text",
                line = list(color = col_fuente[["DAYCENT (mediana)"]], width = 3, dash = "dash"),
                marker = list(size = 8, color = col_fuente[["DAYCENT (mediana)"]]))
    for (f in unique(obs$Modelo)) {
      d <- obs %>% filter(Modelo == f) %>% arrange(Estacion_Num)
      p <- p %>% add_trace(
        x = d$Estacion_Num, y = d$OBS, type = "scatter", mode = "lines+markers",
        name = unname(etiqueta_fuente[f]),
        line = list(color = col_fuente[[f]], width = 2), marker = list(size = 7, color = col_fuente[[f]]),
        text = estaciones_lab[d$Estacion_Num],
        hovertemplate = paste0("<b>%{text}</b><br>", etiqueta_fuente[f], ": %{y:,.0f} kg/ha<extra></extra>"))
    }
    p %>%
      layout(
        title = list(text = paste0("Biomasa seca por estación: ", nombre_de[clave]), x = 0.02),
        xaxis = list(title = "", tickvals = 1:4, range = c(0.8, 4.2), zeroline = FALSE,
                     ticktext = paste0(estaciones_lab, "<br><span style='font-size:10px;color:#888'>",
                                       estacion_meses, "</span>")),
        yaxis = list(title = "Biomasa seca (kg/ha por estación)", rangemode = "tozero"),
        legend = list(orientation = "h", y = -0.18),
        hovermode = "closest",
        separators = ",."
      ) %>%
      config_plotly(paste0("estacional_", clave))
  })

  # Resumen por fuente (idea original: boxplot de percentiles y observados)
  output$plot_resumen <- renderPlotly({
    clave <- zona_sel(); req(clave)
    sim <- percentiles_est %>% filter(ZAgrEc == clave) %>%
      pivot_longer(starts_with("Perc_"), values_to = "valor") %>%
      transmute(fuente = "DAYCENT (mediana)", etiqueta = "DAYCENT (percentiles)", valor)
    obs <- observados %>% filter(ZAgrEc == clave) %>%
      transmute(fuente = Modelo, etiqueta = unname(etiqueta_fuente[Modelo]), valor = OBS)
    d <- bind_rows(sim, obs)
    niveles <- unique(d$etiqueta)
    cols <- unname(col_fuente[unique(d$fuente)])
    d$etiqueta <- factor(d$etiqueta, levels = niveles)
    plot_ly(d, x = ~etiqueta, y = ~valor, color = ~etiqueta, colors = setNames(cols, niveles),
            type = "box", boxmean = TRUE, hoverinfo = "y") %>%
      layout(showlegend = FALSE, xaxis = list(title = ""),
             yaxis = list(title = "Biomasa seca (kg/ha)", rangemode = "tozero"),
             separators = ",.") %>%
      config_plotly(paste0("resumen_", clave))
  })

  # ---- Gráfico mensual ------------------------------------------------------
  output$plot_mensual <- renderPlotly({
    clave <- zona_sel(); req(clave)
    d <- mensual %>% filter(ZAgrEc == clave)
    if (nrow(d) == 0) return(grafico_vacio("Sin simulaciones para esta zona"))
    pct <- d %>% group_by(mesN) %>%
      summarise(P10 = quantile(MS.MES, .10), P25 = quantile(MS.MES, .25),
                P50 = quantile(MS.MES, .50), P75 = quantile(MS.MES, .75),
                P90 = quantile(MS.MES, .90), Promedio = mean(MS.MES), .groups = "drop")
    estilos <- list(P90 = list("#9ecae1", "dot"), P75 = list("#6baed6", "dash"),
                    P50 = list("#08519c", "solid"), P25 = list("#6baed6", "dash"),
                    P10 = list("#9ecae1", "dot"))
    p <- plot_ly() %>%
      add_boxplot(data = d, x = ~mesN, y = ~MS.MES, name = "Distribución mensual",
                  marker = list(color = "#adb5bd", size = 3), line = list(color = "#868e96"),
                  fillcolor = "rgba(173,181,189,0.35)", hoverinfo = "skip")
    for (k in names(estilos)) {
      p <- p %>% add_trace(
        x = pct$mesN, y = pct[[k]], type = "scatter", mode = "lines",
        name = paste("Percentil", sub("P", "", k)),
        line = list(color = estilos[[k]][[1]], dash = estilos[[k]][[2]], width = ifelse(k == "P50", 3, 2)),
        hovertemplate = paste0("Percentil ", sub("P", "", k), ": %{y:,.0f} kg/ha<extra></extra>"))
    }
    p %>%
      add_trace(x = pct$mesN, y = pct$Promedio, type = "scatter", mode = "markers", name = "Promedio",
                marker = list(color = "#1f77b4", size = 8),
                hovertemplate = "Promedio: %{y:,.0f} kg/ha<extra></extra>") %>%
      layout(
        title = list(text = paste0("Biomasa seca mensual simulada: ", nombre_de[clave]), x = 0.02),
        xaxis = list(title = "", tickvals = 1:12, ticktext = meses_lab),
        yaxis = list(title = "Biomasa seca (kg/ha por mes)", rangemode = "tozero"),
        legend = list(orientation = "h", y = -0.12),
        hovermode = "x unified", separators = ",."
      ) %>%
      config_plotly(paste0("mensual_", clave))
  })

  # ---- Planificación --------------------------------------------------------
  plan <- reactive({
    req(zona_sel(), input$prob)
    q <- 1 - input$prob / 100
    est <- datos_est() %>% group_by(Estacion) %>%
      summarise(valor = quantile(Total_MS, q), mediana = median(Total_MS), .groups = "drop") %>%
      mutate(orden = match(Estacion, estaciones_cod)) %>% arrange(orden)
    a <- datos_anual()
    tibble(
      Periodo = c(paste0(estaciones_lab[est$orden], " (", estacion_meses[est$orden], ")"), "Año completo"),
      valor   = c(est$valor, quantile(a, q)),
      mediana = c(est$mediana, median(a))
    )
  })

  output$texto_plan <- renderUI({
    req(input$prob)
    h4(sprintf("Biomasa seca que se alcanza o supera en %d de cada 100 años", input$prob))
  })

  output$tabla_plan <- renderTable({
    plan() %>%
      transmute(
        Período = Periodo,
        !!sprintf("kg/ha con %d%% de probabilidad", input$prob) := fmt_kg(valor),
        `Año típico (mediana)` = fmt_kg(mediana),
        `Diferencia con el año típico` = paste0(round(100 * (valor / mediana - 1)), " %")
      )
  }, striped = TRUE, hover = TRUE, width = "100%", align = "lrrr")

  output$descargar_zona <- downloadHandler(
    filename = function() paste0("biomasa_", zona_sel(), ".csv"),
    content = function(file) {
      datos_est() %>%
        transmute(zona = nombre_de[ZAgrEc], anio = Year_adj,
                  estacion = estaciones_lab[match(Estacion, estaciones_cod)],
                  biomasa_kg_ha = Total_MS) %>%
        arrange(anio, match(estacion, estaciones_lab)) %>%
        write.csv(file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )

  # ---- Tabla de datos -------------------------------------------------------
  tabla_datos <- reactive({
    sim <- estacional_anual %>%
      transmute(ZAgrEc, Fuente = "Simulado DAYCENT", Año = as.integer(Year_adj),
                Estacion, Biomasa = round(Total_MS))
    obs <- observados %>%
      transmute(ZAgrEc, Fuente = unname(etiqueta_fuente[Modelo]), Año = NA_integer_,
                Estacion, Biomasa = round(OBS))
    d <- bind_rows(obs, sim)
    if (!isTRUE(input$tabla_todas) && !is.null(zona_sel())) d <- d %>% filter(ZAgrEc == zona_sel())
    d %>%
      mutate(Zona = unname(nombre_de[ZAgrEc]),
             Estación = factor(estaciones_lab[match(Estacion, estaciones_cod)], levels = estaciones_lab)) %>%
      arrange(Zona, desc(is.na(Año)), desc(Año), Estación) %>%
      select(Zona, Fuente, Año, Estación, `Biomasa seca (kg/ha)` = Biomasa)
  })

  output$tabla_titulo <- renderUI({
    if (!isTRUE(input$tabla_todas) && !is.null(zona_sel()))
      p(strong("Mostrando: "), paste0(nombre_de[zona_sel()], ". Los datos observados (sin año) aparecen primero."))
    else
      p(strong("Mostrando todas las zonas."), " Elija una zona en la lista o el mapa para filtrar.")
  })

  output$tabla <- renderDT({
    datatable(
      tabla_datos(), rownames = FALSE, filter = "top", class = "cell-border stripe compact",
      options = list(pageLength = 25, lengthMenu = c(10, 25, 50, 100),
                     language = idioma_dt)
    ) %>%
      formatStyle("Fuente", backgroundColor = styleEqual(
        c("Simulado DAYCENT", unname(etiqueta_fuente)),
        c("#e7f1fa", "#fbe4f0", "#fde8d9", "#f3efcc", "#dff1e3"))) %>%
      formatRound("Biomasa seca (kg/ha)", digits = 0, mark = ".", dec.mark = ",")
  })

  output$descargar_tabla <- downloadHandler(
    filename = function() "biomasa_pasturas_estacional.csv",
    content = function(file) write.csv(tabla_datos(), file, row.names = FALSE, fileEncoding = "UTF-8")
  )

  # ---- Performance del modelo -----------------------------------------------
  validacion <- observados %>%
    filter(Modelo == "Observed") %>%
    inner_join(percentiles_est %>% select(ZAgrEc, Estacion, Perc_025, Perc_05, Perc_075),
               by = c("ZAgrEc", "Estacion")) %>%
    mutate(Zona = unname(nombre_de[ZAgrEc]),
           Estación = factor(estaciones_lab[Estacion_Num], levels = estaciones_lab))

  output$plot_validacion <- renderPlotly({
    lim <- c(0, max(c(validacion$OBS, validacion$Perc_075)) * 1.05)
    plot_ly(validacion, x = ~OBS, y = ~Perc_05, color = ~Estación,
            colors = setNames(col_estacion, estaciones_lab),
            type = "scatter", mode = "markers", marker = list(size = 10, opacity = 0.85),
            error_y = ~list(type = "data", symmetric = FALSE,
                            array = Perc_075 - Perc_05, arrayminus = Perc_05 - Perc_025,
                            thickness = 1, width = 0),
            text = ~paste0("<b>", Zona, "</b> - ", Estación,
                           "<br>Observado: ", fmt_kg(OBS), " kg/ha",
                           "<br>Simulado (mediana): ", fmt_kg(Perc_05), " kg/ha"),
            hoverinfo = "text") %>%
      add_lines(x = lim, y = lim, inherit = FALSE, name = "Línea 1:1",
                line = list(color = "#999", dash = "dash", width = 1), hoverinfo = "skip") %>%
      layout(xaxis = list(title = "Observado (kg/ha por estación)", range = lim),
             yaxis = list(title = "Simulado DAYCENT, mediana (kg/ha)", range = lim),
             legend = list(orientation = "h", y = -0.2), separators = ",.") %>%
      config_plotly("simulado_vs_observado")
  })

  output$texto_validacion <- renderUI({
    r    <- cor(validacion$OBS, validacion$Perc_05)
    rmse <- sqrt(mean((validacion$Perc_05 - validacion$OBS)^2))
    p(class = "nota",
      sprintf(paste("Cada punto es una zona y estación; las barras van del percentil 25 al 75 simulado.",
                    "Correlación: %s. Error cuadrático medio: %s kg/ha (n = %d)."),
              format(round(r, 2), decimal.mark = ","), fmt_kg(rmse), nrow(validacion)))
  })

  output$plot_estacion_zonas <- renderPlotly({
    d <- estacional_anual %>%
      mutate(Zona = unname(nombre_de[ZAgrEc]),
             Estación = factor(estaciones_lab[match(Estacion, estaciones_cod)], levels = estaciones_lab))
    plot_ly(d, y = ~Zona, x = ~Total_MS, color = ~Estación,
            colors = setNames(col_estacion, estaciones_lab),
            type = "box", orientation = "h", boxpoints = FALSE) %>%
      layout(boxmode = "group",
             xaxis = list(title = "Biomasa seca (kg/ha por estación)"),
             yaxis = list(title = "", autorange = "reversed"),
             legend = list(orientation = "h", y = -0.15), separators = ",.") %>%
      config_plotly("biomasa_estacion_zonas")
  })

  output$plot_mensual_zonas <- renderPlotly({
    d <- mensual %>% mutate(Zona = unname(nombre_de[ZAgrEc]))
    plot_ly(d, x = ~mesN, y = ~MS.MES, color = ~Zona, colors = turbo(10),
            type = "box", boxpoints = FALSE) %>%
      layout(boxmode = "group",
             xaxis = list(title = "", tickvals = 1:12, ticktext = meses_lab),
             yaxis = list(title = "Biomasa seca (kg/ha por mes)"),
             legend = list(title = list(text = "Zona")), separators = ",.") %>%
      config_plotly("biomasa_mensual_zonas")
  })

  output$plot_coneat <- renderPlotly({
    d <- coneat %>%
      filter(Clase_Mapa %in% zonas$clave) %>%
      mutate(Zona = unname(nombre_de[Clase_Mapa])) %>%
      select(Zona, Promedio = promedio, `Desvío est.` = desvio, Mediana = mediana) %>%
      pivot_longer(-Zona, names_to = "Estadistico", values_to = "Valor")
    plot_ly(d, x = ~Zona, y = ~Estadistico, z = ~Valor, type = "heatmap",
            colors = rev(brewer.pal(4, "RdYlBu")),
            text = ~Valor, texttemplate = "%{text}",
            hovertemplate = "%{x}<br>%{y}: %{z}<extra></extra>",
            colorbar = list(title = "Índice", len = 0.9)) %>%
      layout(xaxis = list(title = ""), yaxis = list(title = "")) %>%
      config_plotly("coneat")
  })
}

shinyApp(ui = ui, server = server)
