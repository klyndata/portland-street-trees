# Layers panel: layer switches with their legends, and the basemap.

mod_layers_ui <- function(id) {
  ns <- NS(id)
  layer <- function(id, label, value, legend = NULL) {
    div(class = "layer", checkboxInput(ns(id), label, value), legend)
  }
  first_view <- VIEWS[[1]]
  tagList(
    layer("trees", "Street trees", first_view$trees, uiOutput(ns("tree_legend"))),
    layer("shading", "Map shading", first_view$shading, uiOutput(ns("shading_legend"))),
    layer("boundaries", "Neighborhood boundaries", TRUE),
    selectInput(ns("basemap"), "Basemap", choices_from(BASEMAPS), selectize = FALSE)
  )
}

# Returns a reactive for each layer's visibility, and the basemap's key.
mod_layers_server <- function(id, db, state, filters, style, shading) {
  moduleServer(id, function(input, output, session) {
    # Only the checkbox and the saved views switch layers; choosing a place never does.
    observeEvent(state$view$get(), {
      view <- VIEWS[[state$view$get()]]
      updateCheckboxInput(session, "trees", value = view$trees)
      updateCheckboxInput(session, "shading", value = view$shading)
    })

    output$tree_legend <- renderUI({
      req(input$trees)
      colors <- TREE_STYLES[[style$tree_style()]]$colors
      classes <- tree_classes(db$trees, style$tree_style())[filters$shown()]
      legend_list(colors, names(colors), tabulate(classes, length(colors)))
    })
    output$shading_legend <- renderUI({
      req(input$shading)
      legend <- shading()$legend
      if (is.null(legend)) {
        return(note("No street trees match the filter."))
      }
      tagList(
        note(METRICS[[shading()$metric]]$label),
        legend_list(
          c(legend$color, if (shading()$unit == "hood") NO_DATA_COLOR),
          c(legend$label, if (shading()$unit == "hood") NOT_RESIDENTIAL),
          swatch = "box"
        )
      )
    })

    list(
      trees = reactive(input$trees),
      shading = reactive(input$shading),
      boundaries = reactive(input$boundaries),
      basemap = reactive(input$basemap)
    )
  })
}
