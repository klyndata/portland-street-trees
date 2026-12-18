# Wires the modules together. Modules talk through `state` (see state.R) and the
# reactives they return, never through each other's inputs.

app_server <- function(input, output, session, db) {
  state <- new_state(db$most_in_need)

  filters <- mod_filters_server("filters", db, state)
  style <- mod_style_server("style", state)
  shading <- reactive(shading_layer(db, style$shading(), filters$matches(), state$hood()))
  layers <- mod_layers_server("layers", db, state, filters, style, shading)

  # Selected trees still passing the filter, or NULL; then the rows the panels describe.
  selected <- reactive(if (!is.null(state$selection())) state$selection() & filters$shown())
  scope <- reactive(which(selected() %||% filters$shown()))
  has_selection <- reactive(!is.null(state$selection()))

  mod_map_server("map", db, state, filters, selected, layers, style, shading)
  mod_ranking_server("ranking", db, state)
  mod_identify_server("identify", db, state)
  mod_statistics_server("statistics", db, scope, has_selection, filters$place)
  mod_attribute_table_server("table", db, state, scope)
  mod_report_server("report", db, state, style)

  # ---- Toolbar and tabs ----
  observeEvent(input$view, {
    view <- req(VIEWS[[input$view]])
    if (view$extent == "hood") state$hood(state$hood() %||% db$most_in_need)
    state$view$send(input$view)
    state$tab$send(view$tab)
    zoom_to(state, db, view$extent)
  })

  # The toolbar picker follows state$hood; a choice made there arrives as hood_choice (see
  # shell.js). It moves the map only while that is zoomed to one neighborhood.
  observe(updateSelectInput(session, "hood", selected = state$hood() %||% ""))
  observeEvent(input$hood_choice, {
    if (input$hood_choice == "") {
      return(deselect_hood(state, db))
    }
    identify_item(state, "hood", input$hood_choice)
    if (identical(state$camera$get()$extent, "hood")) zoom_to(state, db, "hood")
  })
  observeEvent(input$clear, {
    state$selection(NULL)
    state$item(NULL)
  })
  observeEvent(state$tab$get(), {
    updateTabsetPanel(session, "tabs", selected = state$tab$get())
  })

  output$count <- renderText(sprintf(
    "%s street trees %s", fmt(length(scope())), if (has_selection()) "selected" else "in the filter"
  ))
}
