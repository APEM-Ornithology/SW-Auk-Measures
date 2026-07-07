
library(shiny)
library(dplyr)
library(tidyr)
library(ggplot2)
library(DT)
library(scales)
library(bslib)
library(leaflet)

source("R/branding.R")
source("R/data.R")
source("R/helpers.R")
source("R/allocation.R")
source("R/ui.R")
source("R/server.R")

shinyApp(
  ui = ui,
  server = server
)
