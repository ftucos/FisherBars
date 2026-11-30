# Loaded once at start-up, before ui.R / server.R and the files in R/

library(shiny)
library(bslib)
library(rhandsontable)
library(colourpicker)
library(dplyr)
library(ggplot2)

# Default colours: distinguishable with the common forms of colour blindness
default_colors <- c("#2A78D6", "#EB6834")
