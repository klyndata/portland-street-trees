# Where Portland Needs Trees Most: a QGIS-style map and printable report.
# Shiny sources every file in R/ before this one. See README.md for the layout.

library(shiny)
library(bslib)
library(leaflet)

# Read once and shared, read-only, by every session.
db <- load_app_data("data")

shinyApp(
  ui = app_ui(db),
  server = function(input, output, session) app_server(input, output, session, db)
)
