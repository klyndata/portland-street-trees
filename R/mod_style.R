# Map style, at the bottom of the Details tab: how the street trees and the map shading are
# drawn, on screen and in the report.

mod_style_ui <- function(id) {
  ns <- NS(id)
  select <- function(id, label, choices) selectInput(ns(id), label, choices, selectize = FALSE)
  opacity <- function(id, value) {
    sliderInput(ns(id), "Opacity (%)", 10, 100, value, ticks = FALSE)
  }
  tagList(
    h3("Street trees"),
    select("tree_style", "Color by", choices_from(TREE_STYLES)),
    checkboxInput(ns("tree_scale"), "Size by trunk diameter when zoomed in", TRUE),
    opacity("tree_opacity", 90),
    h3("Map shading"),
    select("unit", "Areas", AREA_UNITS),
    select("metric", "Value", choices_from(METRICS)),
    selectInput(
      ns("mode"), "Mode", CLASS_MODES,
      selected = VIEWS[[1]]$mode, selectize = FALSE
    ),
    sliderInput(ns("n_classes"), "Classes", 3, 7, 5, step = 1, ticks = FALSE),
    select("ramp", "Color ramp", names(RAMPS)),
    opacity("shading_opacity", 80)
  )
}

# Returns reactives with the options of each layer. Opacity is separate from the
# shading options so that moving its slider does not reclassify the map.
mod_style_server <- function(id, state) {
  moduleServer(id, function(input, output, session) {
    observeEvent(state$view$get(), {
      view <- VIEWS[[state$view$get()]]
      updateSelectInput(session, "unit", selected = view$unit)
      updateSelectInput(session, "metric", selected = view$metric)
      updateSelectInput(session, "mode", selected = view$mode)
    })

    # Some values exist only for whole neighborhoods, which rules out hexagons.
    hoods_only <- function(metric) !is.null(METRICS[[metric]]$hood_field)
    observeEvent(input$metric, {
      if (hoods_only(input$metric)) updateSelectInput(session, "unit", selected = "hood")
    })
    observeEvent(input$unit, {
      if (input$unit == "hex" && hoods_only(input$metric)) {
        updateSelectInput(session, "metric", selected = "density")
      }
    })

    list(
      trees = reactive(list(
        style = input$tree_style, scale = input$tree_scale, opacity = input$tree_opacity / 100
      )),
      tree_style = reactive(input$tree_style),
      shading = reactive(list(
        unit = input$unit, metric = input$metric, mode = input$mode,
        n_classes = input$n_classes, ramp = input$ramp
      )),
      shading_opacity = reactive(input$shading_opacity / 100)
    )
  })
}
