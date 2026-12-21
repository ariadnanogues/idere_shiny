################################################################################
### SCRIPT PROYECTO FINAL: VISUALIZACIÓN INTERACTIVA DE DATOS CON R Y SHINY  ###
################################################################################

### CARGAMOS LOS PAQUETES A UTILIZAR

library(shiny)
library(dplyr)
library(readxl)
library(bslib)
library(here)
library(ggplot2)
library(plotly)
library(DT)
library(leaflet)
library(geouy)

################################################################################

### ZONA DE PRUEBAS


TITULO <- "Índice de Desarrollo Regional de Uruguay (2006-2022)"

# COLORES
COLOR_PRINCIPAL  <- "#F768A1"
COLOR_SECUNDARIO <- "#FA9FB5"
COLOR_FONDO      <- "#FFFFFF"
COLOR_TEXTO      <- "#c2346d"
COLOR_NAVEGACION <- "#702644"

FUENTE_TEXTO   <- "Roboto Condensed"
FUENTE_TITULOS <- "IBM Plex Sans Condensed"

LADO_BARRA <- "left"

ALTO_GRAFICO <- "500px"
ALTO_GRAFICO_LINEA <- "500px"

USAR_BOTON <- TRUE

TEMA_GRAFICO <- theme_minimal(base_size = 12)

FONDO_MAPA <- "Esri.WorldGrayCanvas"
PALETA_MAPAS <- c("#FFF7F3", "#FDE0DD", "#FCC5C0", "#FA9FB5", "#F768A1",
                  "#f7488e", "#e62572", "#e01466", "#49006A")


################################################################################

### ESTÉTICA


tema_curso <- bs_theme(
  version = 5, bg = COLOR_FONDO, fg = COLOR_TEXTO,
  primary = COLOR_PRINCIPAL, secondary = COLOR_SECUNDARIO,
  base_font    = font_google(FUENTE_TEXTO,   local = FALSE),
  heading_font = font_google(FUENTE_TITULOS, local = FALSE),
  "navbar-bg"  = COLOR_NAVEGACION
)


################################################################################

### CÓDIGO ESTÁTICO


## Importamos la base de datos y filtramos las filas que no corresponden a 
## ningún departamento

IDERE <- read_excel(here("datos", "datos_idere_uy.xlsx")) 
IDERE <- filter(IDERE, !Departamento %in% c("Promedio", "Máximo", "Mínimo"))

departamentos <- sort(unique(IDERE$Departamento)) ## Vector con los departamentos
anios <- sort(unique(IDERE$Anio)) ## Vector con los años


indicadores_educacion <- c("Educación",
                           "Alfabetismo",
                           "Accesos a estudios terciarios",
                           "Asistencia a educación Inicial",
                           "Años de educación promedio",
                           "Promoción Educación Media CB")

options(shiny.sanitize.errors = FALSE)



################################################################################

### INTERFAZ (UI)


### BARRA LATERAL PLEGABLE

## Creamos la barra lateral con los controles
barra <- sidebar( 
  title = h4(strong("Filtros")),
  position = LADO_BARRA,
  
  ## Creamos el slider para seleccionar el año 
  sliderInput("anios", "Año:", 
              min = min(anios), max = max(anios), value = max(anios), step = 1, sep = ""),
  
  ## Creamos el desplegable para elegir el indicador
  selectInput("dimension", "Indicador:", 
              choices = indicadores_educacion,
              selected = "Educación"),
  
  ## Creamos el botón para aplicar los filtros si USAR_BOTON es TRUE
  if (USAR_BOTON) {actionButton("aplicar", "Aplicar filtros", class = "btn-primary")},
  
  p("Los valores del IDERE se expresan entre 0 y 1."), 
  hr(),
)   


### CONTENIDO DE LA PESTAÑA "EDUCACIÓN"

panel_educacion <- layout_columns( ## Creamos la pestaña "Educación"
  col_widths = c(6, 6, 12, 12),
  div(h4("Mapa según valor del indicador por departamento"), ## Creamos la sección del mapa 
      leafletOutput("mapa_educacion", height = ALTO_GRAFICO)),
  
  div(h4("Valor del indicador por departamento"), ## Creamos la sección del gráfico de barras    
      plotlyOutput("grafico_educacion", height = ALTO_GRAFICO)),   
  
  hr(),
  
  div(h4("Evolución del indicador por departamento"), ## Creamos la sección del gráfico de evolución
      selectInput("departamentos_evolucion", "Seleccionar departamentos:", ## Creamos un desplegable para seleccionar 
                  choices = departamentos,                                 ## los departamentos mostrados en el gráfico 
                  selected = c("Montevideo", "Canelones", "Maldonado"),
                  multiple = TRUE),
      
      br(),
      
      plotlyOutput("evolucion_educacion", width = "100%", height = ALTO_GRAFICO_LINEA))
)

### BARRA DE NAVEGACIÓN Y PESTAÑA "EDUCACIÓN"

ui <- page_navbar(
  title = TITULO,
  theme = tema_curso,
  sidebar = barra,
  fillable = FALSE,
  navbar_options = navbar_options(theme = "dark"),
  
  nav_panel("Educación",
            h2(strong("Educación")),
            p(em("Fuente: elaboración propia a partir del Conjunto de datos del
                 Índice de Desarrollo Regional (2006-2022).")), 
            panel_educacion),
  
  nav_panel("Fuentes",
            h2(strong("Acerca de los datos utilizados para la app")),
            p("Fuente: Rodríguez Miranda, Adrian; Centurión, Irene; Pérez Fernández, 
              Martín (2025), Conjunto de datos del Índice 
              de Desarrollo Regional de Uruguay 2006-2022,
              Repositorio de datos abiertos de investigación de Uruguay.
              Enlace: https://doi.org/10.60895/REDATA/AZDJPJ,")
))


################################################################################

### SERVIDOR (SERVER)


server <- function(input, output, session) {
  
  ## Generamos la reactividad de los datos según el año y dimensión seleccionadas  
  datos_filtrados <- reactive({ 
    req(input$anios)
    req(input$dimension)
    
    d <- IDERE[IDERE$Anio == input$anios, ]
    
    d$valor <- d[[input$dimension]] ## Guarda los valores de la dimensión seleccionada
    
    
    d$indicador <- input$dimension ## Guarda el indicador para usarlo en el título
    
    req(nrow(d) > 0)
    d
  })
  
  datos_con_boton <- eventReactive(input$aplicar, { ## Guarda los datos filtrados al pulsar el botón
    datos_filtrados()
  }, ignoreNULL = FALSE)
  
  
  if (USAR_BOTON) { ## Los datos se actualizan al presionar el botón 
    datos <- datos_con_boton
  } else {
    datos <- datos_filtrados
  }
 

### GRÁFICO DE BARRAS HORIZONTALES
  
  ## Creamos el gráfico de barras horizontales
  output$grafico_educacion <- renderPlotly({ 
    ## El eje de y se ordena según el valor del indicador
    l <- ggplot(datos(), aes(x = valor, y = reorder(Departamento, valor), 
                             text = valor)) +
      geom_col(fill = COLOR_PRINCIPAL) +
      labs(x = "Valor IDERE (0-1)", y = "Departamento") + ## Seleccionamos las varibles para cada eje
      TEMA_GRAFICO
    ggplotly(l, tooltip = "text") ## Generamos el la etiqueta reactiva al  
  })                              ## pasar el cursor por arriba de las barras 
  
  
  
### MAPA CON VALORES POR DEPARTAMENTO
  
  ## Cargamos los datos del mapa del paquete geouy - se cargan en el server para no sobrecargar el inicio de la app
  departamentos_mapa <- reactive({ 
    mapa <- geouy::load_geouy("Departamentos", crs = 4326)
    
    mapa$clave <- toupper(
      iconv(mapa$nombre, from = "UTF-8", to = "ASCII//TRANSLIT"))
    
    mapa
  })
  
  ## Creamos el mapa con los departamentos coloreados según el valor del indicador 
  output$mapa_educacion <- renderLeaflet({ 
    d <- datos()
    d$clave <- toupper(iconv(d$Departamento, from = "UTF-8", to = "ASCII//TRANSLIT"))
    
    mapa <- left_join(
      departamentos_mapa(),
      d[, c("clave", "valor")],
      by = "clave")
    
    ## Seleccionamos las características estéticas del mapa
    colores <- colorNumeric(PALETA_MAPAS, domain = c(0, 1), na.color = "transparent") 
    
    leaflet(mapa) |> 
      addProviderTiles(FONDO_MAPA) |>
      addPolygons(
        fillColor = ~colores(valor), 
        color = "white",
        weight = 1,
        fillOpacity = 0.8,
        label = ~paste0(nombre, ": ", ifelse(is.na(valor), "sin dato", round(valor, 3)))) |>
      addLegend(pal = colores, values = c(0, 1), title = unique(d$indicador)[1],
                position = "bottomright")
  })
  
  
  
### GRÁFICO DE EVOLUCIÓN 
  
  ## Creamos un gráfico de líneas que muestre la evolución del valor del indicador por departamento
  output$evolucion_educacion <- renderPlotly({ 
    req(input$departamentos_evolucion) ## Generamos la reactividad
    indicador <- datos()$indicador[1]
    d <- IDERE[
      IDERE$Departamento %in% input$departamentos_evolucion,]
    d$valor <- d[[indicador]]
    grafico <- ggplot(d,
                      aes(
                        x = Anio,
                        y = valor,
                        colour = Departamento,
                        group = Departamento)) +
      geom_line() + ## Seleccionamos el tipo de gráfico 
      geom_point() +
      scale_x_continuous(breaks = anios) +
      labs(
        x = "Año",
        y = "Puntaje IDERE",
        colour = "Departamento") +
      TEMA_GRAFICO
    
    ggplotly(grafico)})
  
  
}

################################################################################

### ARRANCAR LA APP


shinyApp(ui = ui, server = server)





