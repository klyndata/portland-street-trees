# Top of the Details tab: everything recorded about the tree or area that was clicked, or
# the current neighborhood until something is.

mod_identify_ui <- function(id) uiOutput(NS(id, "details"))

mod_identify_server <- function(id, db, state) {
  moduleServer(id, function(input, output, session) {
    output$details <- renderUI({
      item <- state$item()
      if (is.null(item)) {
        if (!is.null(state$selection())) {
          return(NULL)
        }
        if (is.null(state$hood())) {
          return(note("Click a neighborhood on the map, or double-click one in the ranking."))
        }
        item <- list(kind = "hood", index = state$hood())
      }
      if (item$kind == "tree") {
        tree_details(db, item$index, session$ns("photos"))
      } else {
        area_details(db, item, session$ns("photos"))
      }
    })

    observeEvent(input$photos, showModal(photo_popup(db, input$photos)))
  })
}

# `photos_input` is the input told which species to show photos of.
tree_details <- function(db, index, photos_input) {
  tree <- db$trees[index, ]
  tagList(
    h3(as.character(tree$species)),
    p(tags$em(as.character(tree$latin))),
    tree_photo(db, tree, photos_input),
    facts_table(list(
      "Address" = tree$address,
      "Neighborhood" = db$hoods$name[tree$hood],
      "Condition" = as.character(tree$condition),
      "Trunk diameter" = paste(fmt(tree$diameter, 1), "in"),
      "Functional type" = as.character(tree$type),
      "Mature size" = as.character(tree$size),
      "Overhead wires" = as.character(tree$wires),
      "Planting site" = as.character(tree$site),
      "Site width" = paste(fmt(tree$width, 1), "ft"),
      "Surveyed" = format(tree$date, "%B %e, %Y"),
      "Record ID" = tree$id
    ))
  )
}

# `photos_input` is the input told which kind of tree was clicked.
area_details <- function(db, item, photos_input) {
  area <- sf::st_drop_geometry(area_table(db, item$kind))[item$index, ]
  trees <- db$trees[which(db$trees[[item$kind]] == item$index), ]
  n <- nrow(trees)
  top <- utils::head(sort(table(droplevels(trees$species)), decreasing = TRUE), 5)

  standing <- function(basis) {
    ranking <- db$ranking[[basis]]
    place <- standing_of(ranking, item$index)
    if (is.null(place)) {
      return("Not ranked: not residential")
    }
    wording <- if (basis == "need") highest_need else lowest
    to_sentence(sprintf("%s of %d", wording(place$rank), ranking$n))
  }
  is_hood <- item$kind == "hood"
  canopy_facts <- if (is_hood) {
    list(
      "Need for trees" = standing("need"),
      "City priority, 2025" = sprintf("%d of 3 (1 is highest)", area$priority),
      "Land zoned residential" = fmt_percent(area$residential_share, 0),
      "Lower-income households" = fmt_percent(area$low_income, 0),
      "Tree canopy, 2019" = fmt_percent(area$canopy),
      "Canopy rank" = standing("canopy"),
      "Tree canopy, 2014" = fmt_percent(area$canopy_2014)
    )
  }

  tagList(
    h3(area$name),
    facts_table(c(canopy_facts, list(
      "Street trees" = fmt(n),
      "Acres of land" = fmt(area$acres, if (is_hood) 0 else 1),
      "Street trees per acre" = fmt(n / area$acres, 2),
      "Street tree rank" = if (is_hood) standing("street") else "Not ranked"
    ), if (!is_hood) {
      list("Poor or dead" = if (n) fmt_percent(100 * mean(trees$is_poor)) else "-")
    })),
    # The statistics below cover a neighborhood's trees, but not one hexagon's.
    if (n && !is_hood) {
      bar_table(names(top), as.numeric(top), fmt(as.numeric(top)),
        title = "Most common street trees (click for photos)", input_id = photos_input
      )
    },
    note("Click the map for another place. Zoom in to pick a single tree.")
  )
}
