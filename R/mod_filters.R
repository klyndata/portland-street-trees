# Filter panel: which street trees count everywhere except the report.

mod_filters_ui <- function(id, db) {
  ns <- NS(id)
  category_inputs <- lapply(names(FILTER_FIELDS), function(field) {
    levels <- levels(db$trees[[field]])
    tags$details(
      tags$summary(FILTER_FIELDS[[field]]),
      checkboxGroupInput(ns(field), NULL, levels, selected = levels)
    )
  })
  tagList(
    radioButtons(
      ns("area"), "Area", c("This neighborhood" = "hood", "All Portland" = "city"),
      inline = TRUE
    ),
    selectizeInput(
      ns("species"), "Species", NULL,
      multiple = TRUE, options = list(placeholder = "All species: click or type")
    ),
    note("Choose one or more to show only those trees."),
    sliderInput(
      ns("diameter"), "Trunk diameter (in)", DIAMETER_RANGE[1], DIAMETER_RANGE[2],
      DIAMETER_RANGE,
      ticks = FALSE
    ),
    category_inputs,
    actionButton(ns("reset"), "Clear filter", class = "btn-sm")
  )
}

# Returns two reactives, logical over all trees: `matches` ignores the area choice,
# `shown` applies it. `place` names that area.
mod_filters_server <- function(id, db, state) {
  moduleServer(id, function(input, output, session) {
    updateSelectizeInput(
      session, "species",
      choices = sort(levels(db$trees$species)), server = TRUE
    )

    criteria <- debounce(reactive({
      fields <- c("area", "species", "diameter", names(FILTER_FIELDS))
      stats::setNames(lapply(fields, function(field) input[[field]]), fields)
    }), 250)

    observeEvent(input$reset, {
      updateSelectizeInput(session, "species", selected = character(0))
      updateSliderInput(session, "diameter", value = DIAMETER_RANGE)
      for (field in names(FILTER_FIELDS)) {
        updateCheckboxGroupInput(session, field, selected = levels(db$trees[[field]]))
      }
    })

    observeEvent(state$view$get(), updateRadioButtons(session, "area", selected = "hood"))

    one_hood <- reactive(criteria()$area == "hood" && !is.null(state$hood()))
    matches <- reactive(match_trees(db$trees, criteria()))
    list(
      matches = matches,
      place = reactive({
        if (one_hood()) db$hoods$name[state$hood()] else "Portland"
      }),
      shown = reactive({
        if (one_hood()) matches() & db$trees$hood == state$hood() else matches()
      })
    )
  })
}
