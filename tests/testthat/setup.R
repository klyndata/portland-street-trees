# The app's functions, and the real prepared data: it is static, so the figures the app
# states can be checked against it.
app_dir <- normalizePath(testthat::test_path("../.."))
shiny::loadSupport(app_dir, renv = globalenv(), globalrenv = NULL)
library(shiny)
library(leaflet)
db <- load_app_data(file.path(app_dir, "data"))

hood_id <- function(name) match(name, db$hoods$name)
st_johns <- hood_id("St. Johns")

all_criteria <- function(...) {
  fields <- names(FILTER_FIELDS)
  everything <- stats::setNames(lapply(fields, function(f) levels(db$trees[[f]])), fields)
  utils::modifyList(c(everything, list(species = NULL, diameter = DIAMETER_RANGE)), list(...))
}
