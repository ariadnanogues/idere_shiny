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

