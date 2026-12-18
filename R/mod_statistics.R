# Middle of the Details tab: a summary of the selected trees, or of those passing the filter.

mod_statistics_ui <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("title")),
    selectInput(ns("field"), "Field", STATISTIC_FIELDS, selectize = FALSE),
    uiOutput(ns("summary"))
  )
}

# `place` is a reactive naming where the trees are.
mod_statistics_server <- function(id, db, scope, has_selection, place) {
  moduleServer(id, function(input, output, session) {
    output$title <- renderUI(h3(
      if (has_selection()) "Selected street trees" else paste("Street trees in", place())
    ))
    output$summary <- renderUI({
      if (!length(scope())) {
        return(note("No street trees match the filter."))
      }
      statistics_summary(
        db$trees, scope(), input$field, has_selection(),
        photos_input = session$ns("photos")
      )
    })

    observeEvent(input$photos, showModal(photo_popup(db, input$photos)))
  })
}

# `photos_input` is the input told which species was clicked.
statistics_summary <- function(trees, rows, field, has_selection, photos_input,
                               max_bars = 12) {
  some <- trees[rows, ]
  is_everything <- length(rows) == nrow(trees)
  shares <- level_shares(some[[field]])
  n_present <- sum(shares > 0)

  keep <- if (field %in% ORDERED_FIELDS) {
    seq_along(shares)
  } else {
    utils::head(order(-shares), min(max_bars, n_present))
  }
  reference <- if (!is_everything) level_shares(trees[[field]])[keep]

  tagList(
    facts_table(list(
      "Street trees" = fmt(nrow(some)),
      "Different species" = fmt(length(count_species(some$species))),
      "Median diameter" = paste(fmt(stats::median(some$diameter), 1), "in"),
      "Poor or dead" = fmt_percent(100 * mean(some$is_poor))
    )),
    bar_table(
      names(shares)[keep], shares[keep], fmt_percent(shares[keep]), reference,
      title = if (field == "species") "Click a name for photos",
      input_id = if (field == "species") photos_input
    ),
    note(
      if (has_selection) "Selected street trees. " else "Street trees passing the filter. ",
      if (!is_everything) "Black tick: all of Portland. ",
      if (length(keep) < n_present) sprintf("Top %d of %d.", max_bars, n_present)
    )
  )
}
