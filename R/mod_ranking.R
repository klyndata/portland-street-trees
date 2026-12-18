# Ranking tab: every neighborhood from the one most in need, or the sparsest. Clicking one
# picks it out here and on the map, clicking it again lets go, and double-clicking also
# opens its details.

mod_ranking_ui <- function(id) {
  ns <- NS(id)
  tagList(
    selectInput(ns("basis"), "Rank by", RANKING_BASES, selectize = FALSE),
    div(class = "ranking-summary", uiOutput(ns("summary"))),
    note("Click to find it on the map. Double-click for details."),
    uiOutput(ns("list"))
  )
}

mod_ranking_server <- function(id, db, state) {
  moduleServer(id, function(input, output, session) {
    observeEvent(state$view$get(), {
      updateSelectInput(session, "basis", selected = VIEWS[[state$view$get()]]$basis)
    })
    observeEvent(input$pick, {
      if (identical(as.integer(input$pick), state$hood())) {
        deselect_hood(state, db)
      } else {
        select_item(state, "hood", input$pick)
      }
    })
    observeEvent(input$open, identify_item(state, "hood", input$open))

    output$summary <- renderUI(ranking_summary(db, input$basis, state$hood()))

    # Choosing a neighborhood only moves the highlight. Redrawing the list would pull rows out
    # from under the mouse between the clicks of a double-click.
    output$list <- renderUI(ranking_list(
      db$ranking[[input$basis]], isolate(state$hood()), session$ns("pick"), session$ns("open"),
      suffix = if (shows_canopy(input$basis)) "%" else "", tiers = input$basis == "need"
    ))
    observe(session$sendCustomMessage("highlight-rank", list(id = state$hood() %||% "")))
  })
}

shows_canopy <- function(basis) basis %in% c("need", "canopy")

# Headline figure and a sentence on how the chosen neighborhood stands, or the median
# neighborhood's figure if none is chosen.
ranking_summary <- function(db, basis, hood = NULL) {
  ranking <- db$ranking[[basis]]
  if (is.null(hood)) {
    return(ranking_headline(
      "All Portland", ranking$median, basis, sprintf("Median of %d neighborhoods", ranking$n)
    ))
  }
  name <- db$hoods$name[hood]
  place <- standing_of(ranking, hood)
  if (is.null(place)) {
    return(tagList(h3(name), p(NOT_RESIDENTIAL, "here, so it is not ranked.")))
  }
  wording <- if (basis == "need") highest_need else lowest
  standing <- to_sentence(sprintf("%s of %d neighborhoods", wording(place$rank), ranking$n))
  tagList(
    ranking_headline(name, place$value, basis, standing),
    p(ranking_sentence(db, basis, hood))
  )
}

ranking_headline <- function(name, value, basis, standing) {
  if (shows_canopy(basis)) {
    figure <- fmt_percent(value)
    meaning <- sprintf("tree canopy, %d", CANOPY_YEAR)
  } else {
    figure <- fmt(value, 1)
    meaning <- "street trees per acre"
  }
  div(
    class = "headline",
    h3(name), span(class = "big", figure), meaning, div(class = "for", standing)
  )
}

ranking_sentence <- function(db, basis, hood) {
  ranking <- db$ranking[[basis]]
  area <- sf::st_drop_geometry(db$hoods)[hood, ]
  comparison <- compare_to_median(standing_of(ranking, hood)$value, ranking$median)
  switch(basis,
    need = sprintf(
      paste(
        "City priority %d of 3, and %s of households are lower-income. The median",
        "neighborhood has %s canopy."
      ),
      area$priority, fmt_percent(area$low_income, 0), fmt_percent(ranking$median)
    ),
    canopy = sprintf(
      "Canopy counts every tree, not only street trees. This is %s of %s.",
      comparison, fmt_percent(ranking$median)
    ),
    street = sprintf("This is %s of %s.", comparison, fmt(ranking$median, 1)),
    planted = sprintf(
      paste(
        "Counting only land near a street tree, this is %s of %s. %s of its land qualifies,",
        "against %s in the median neighborhood."
      ),
      comparison, fmt(ranking$median, 1), fmt_percent(100 * db$planted_share[hood], 0),
      fmt_percent(100 * db$median_planted_share, 0)
    )
  )
}

TIER_LABELS <- c("City priority 1: highest", "City priority 2", "City priority 3")

# One button per neighborhood, with a line at the median or a heading above each tier.
ranking_list <- function(ranking, hood, pick_id, open_id, suffix = "", tiers = FALSE) {
  table <- ranking$table
  row <- function(i) {
    tags$li(tags$button(
      type = "button", class = if (table$id[i] %in% hood) "rank focus" else "rank",
      !!!input_attrs(pick_id, table$id[i]), `data-double-input` = open_id,
      span(class = "position", table$rank[i]),
      span(class = "name", table$name[i]),
      span(class = "track", span(
        style = css_percent("width", table$value[i], max(table$value))
      )),
      span(class = "value", fmt_small(table$value[i], 1, prefix = "<", suffix = suffix))
    ))
  }
  rows <- lapply(seq_len(nrow(table)), row)
  if (tiers) {
    in_tiers <- lapply(split(rows, table$tier), tagList)
    headings <- lapply(TIER_LABELS[as.integer(names(in_tiers))], tags$li, class = "tier")
    return(tags$ol(class = "ranks", Map(tagList, headings, in_tiers, USE.NAMES = FALSE)))
  }
  median_line <- tags$li(class = "median", paste0("Median: ", fmt(ranking$median, 1), suffix))
  n_below <- sum(table$value < ranking$median)
  tags$ol(class = "ranks", append(rows, list(median_line), after = n_below))
}
