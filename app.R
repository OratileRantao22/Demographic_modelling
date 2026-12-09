# =========================================================
# WILDLIFE POPULATION DEMOGRAPHIC DASHBOARD
# MAIN APPLICATION
# =========================================================

packages <- c(
  "shiny",
  "shinydashboard",
  "readxl",
  "dplyr",
  "tidyr",
  "ggplot2",
  "DT",
  "stringr",
  "lubridate",
  "scales"
)

installed <- rownames(installed.packages())

for (package in packages) {
  if (!package %in% installed) {
    install.packages(package)
  }
}

library(shiny)
library(shinydashboard)
library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(DT)
library(stringr)
library(lubridate)
library(scales)

# Load data dictionary, UI and Server
source("dictionary.R", local = TRUE)
source("ui.R", local = TRUE)
source("server.R", local = TRUE)

# Run application
shinyApp(
  ui = ui,
  server = server
)