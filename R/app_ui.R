# Page skeleton: menus, toolbar, docks and the print layout. Modules fill the docks.

# The title states the problem, with the count taken from the data.
app_title <- function(db) {
  sprintf(
    "Where Portland Needs Trees Most: %d Residential Neighborhoods Short on Shade",
    sum(db$hoods$priority == 1 & db$hoods$is_residential)
  )
}

# The years each source was measured, not when it was downloaded.
data_dates <- function(db) {
  surveyed <- format(range(db$trees$date), "%Y")
  p(
    class = "data-dates",
    tags$b(CANOPY_YEAR), "tree canopy", span(class = "dot-separator", "\u00b7"),
    tags$b(paste(surveyed, collapse = " to ")), "street tree survey"
  )
}

app_ui <- function(db) {
  bootstrapPage(
    theme = bs_theme(version = 5), lang = "en", title = app_title(db),
    tags$head(
      tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
      tags$link(rel = "stylesheet", href = "css/app.css"),
      tags$script(src = "js/tree-map.js"),
      tags$script(src = "js/shell.js"),
      visit_beacon("portland-street-trees")
    ),
    div(
      id = "window",
      phone_note(db),
      menu_bar(db),
      toolbar(db),
      div(id = "workspace", left_dock(db), map_area(), right_dock(db)),
      status_bar()
    ),
    div(
      id = "layout", class = "closed", role = "dialog", `aria-label` = "Print layout",
      div(
        class = "layout-bar", h2("Print layout"),
        icon_button("x", "Close print layout", action_attrs("layout", "close"))
      ),
      mod_report_ui("report")
    )
  )
}

# Shown only on phones (see app.css), where the title does not fit in the menu bar.
phone_note <- function(db) {
  div(
    id = "phone-note",
    div(
      tags$b("Where Portland Needs Trees Most"), data_dates(db),
      p("This map works best on a computer. You can still look around here.")
    ),
    icon_button("x", "Close this note", action_attrs("dismiss", "phone-note"))
  )
}

view_buttons <- function(class = NULL) {
  lapply(names(VIEWS), function(key) {
    text_button(VIEWS[[key]]$label, input_attrs("view", key), class = class)
  })
}

menu_bar <- function(db) {
  div(
    id = "menubar",
    menu(
      "Project",
      text_button("Print layout\u2026", action_attrs("layout", "open")),
      mod_attribute_table_export("table", "Export street trees as CSV\u2026")
    ),
    menu(
      "View",
      text_button("Layers panel", action_attrs("dock", "left")),
      text_button("Analysis panel", action_attrs("dock", "right")),
      text_button("Attribute table", action_attrs("dock", "bottom"))
    ),
    menu("Bookmarks", view_buttons()),
    menu(
      "Help",
      text_button("About the data", action_attrs("tab", "about")),
      tags$a(href = portfolio_urls$portfolio, "More work by Jake Klyn")
    ),
    div(class = "title", h1(app_title(db)), data_dates(db))
  )
}

toolbar <- function(db) {
  separator <- span(class = "separator")
  div(
    id = "toolbar", role = "toolbar", `aria-label` = "Map tools",
    icon_button("printer", "Print layout", action_attrs("layout", "open")),
    separator,
    icon_button(
      "info-circle", "Identify: click a tree or area", action_attrs("tool", "identify"),
      class = "on"
    ),
    icon_button(
      "bounding-box", "Select: drag a box around trees", action_attrs("tool", "select")
    ),
    icon_button("x-square", "Clear selection", input_attrs("clear")),
    separator,
    icon_button("zoom-in", "Zoom in", action_attrs("zoom", 1)),
    icon_button("zoom-out", "Zoom out", action_attrs("zoom", -1)),
    separator,
    icon_button("table", "Attribute table", action_attrs("dock", "bottom")),
    icon_button("layers", "Layers panel", action_attrs("dock", "left")),
    icon_button("bar-chart", "Analysis panel", action_attrs("dock", "right")),
    separator,
    div(class = "views", span("View:"), view_buttons(class = "view")),
    separator,
    div(
      class = "picker",
      selectInput(
        "hood", "Neighborhood:",
        c("All Portland" = "", stats::setNames(db$hoods$id, db$hoods$name)),
        selected = db$most_in_need, selectize = FALSE
      )
    )
  )
}

left_dock <- function(db) {
  div(
    id = "left", class = "dock",
    h2("Layers"),
    div(class = "pad", mod_layers_ui("layers")),
    h2("Filter street trees"),
    div(class = "pad", mod_filters_ui("filters", db))
  )
}

map_area <- function() {
  div(
    id = "center",
    div(id = "canvas", mod_map_ui("map")),
    div(
      id = "bottom", class = "dock closed",
      h2(
        "Street tree attribute table", mod_attribute_table_count("table"),
        icon_button("x", "Close attribute table", action_attrs("dock", "bottom"))
      ),
      div(class = "table-wrap", mod_attribute_table_ui("table"))
    )
  )
}

right_dock <- function(db) {
  tab <- function(title, value, ...) tabPanel(title, value = value, div(class = "pad", ...))
  div(
    id = "right", class = "dock",
    tabsetPanel(
      id = "tabs", type = "tabs",
      tab("Ranking", "ranking", mod_ranking_ui("ranking")),
      tab(
        "Details", "details",
        mod_identify_ui("identify"),
        mod_statistics_ui("statistics"),
        tags$details(class = "map-style", tags$summary("Map style"), mod_style_ui("style"))
      ),
      tab("About", "about", about_text(db))
    )
  )
}

status_bar <- function() {
  div(
    id = "status",
    span(id = "status-count", `aria-live` = "polite", textOutput("count", inline = TRUE)),
    span("Coordinate ", tags$b(id = "status-coordinate", "-")),
    span("Scale ", tags$b(id = "status-scale", "-")),
    span("EPSG:3857")
  )
}

about_text <- function(db) {
  month <- function(date) format(date, "%B %Y")
  tagList(
    h3("Tree canopy"),
    p(
      "The share of a neighborhood's land shaded by trees of any kind, measured from 2019 aerial",
      "laser scans and photos. From the City of Portland's Tree Canopy Explorer, using Metro's",
      "canopy data. 2019 is the latest year published by neighborhood: the city's 2025 study",
      "gives one figure for all of Portland, 32.4%."
    ),
    h3("Need for trees"),
    p(
      "The order starts from the city's own priority tiers, updated in September 2025, which",
      "weigh tree canopy and household income together. Within a tier, the neighborhood with the",
      "least canopy comes first; that last step is this app's, not the city's."
    ),
    p(
      "Lower-income households earn under 80% of the area's median family income, from the",
      "census survey of 2018 to 2022."
    ),
    h3("Street trees"),
    p(sprintf(
      paste(
        "Every active record in the city's Street Tree Inventory: %s trees planted along roads,",
        "surveyed from %s to %s and downloaded in %s. Trees in yards, parks and",
        "natural areas are not included."
      ),
      fmt(nrow(db$trees)), month(min(db$trees$date)), month(max(db$trees$date)),
      month(TREE_LIST_DATE)
    )),
    p(
      "Photos of each kind of tree come from iNaturalist, under the license shown with each one."
    ),
    h3("Neighborhoods"),
    p(sprintf(
      paste(
        "Both use the city's %d neighborhood shapes, which leave out water. Street trees per",
        "acre divides by all of a neighborhood's land, including industry, wetlands and parks.",
        "The %d with under %d%% of their land zoned residential, such as Downtown and the",
        "airport, are gray on the map and not ranked."
      ),
      nrow(db$hoods), sum(!db$hoods$is_residential), MIN_RESIDENTIAL_SHARE
    )),
    p(
      "\"Only land near them\" lays 500-foot hexagons over each neighborhood and counts only those",
      "holding at least one street tree."
    ),
    p(
      "Several southwest neighborhoods have few street tree records but heavy canopy. The data",
      "does not say whether they have few street trees or an unfinished survey."
    )
  )
}
