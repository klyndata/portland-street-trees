# The map. Leaflet draws the areas; www/js/tree-map.js draws the trees on a canvas from
# www/trees.bin and reports clicks and drag boxes, so R never sends 250,000 markers.

mod_map_ui <- function(id) {
  ns <- NS(id)
  tagList(
    leafletOutput(ns("map"), height = "100%"),
    uiOutput(ns("caption"), `aria-live` = "polite")
  )
}

mod_map_server <- function(id, db, state, filters, selected, layers, style, shading) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    proxy <- leafletProxy("map", session)

    output$map <- renderLeaflet({
      bounds <- view_bounds(db, "city")
      leaflet(options = leafletOptions(zoomControl = FALSE, zoomSnap = .5)) |>
        addMapPane("shading", 350) |>
        addMapPane("boundaries", 440) |>
        addMapPane("highlight", 460) |>
        fitBounds(
          bounds[1], bounds[2], bounds[3], bounds[4],
          options = list(paddingTopLeft = MAP_PADDING)
        ) |>
        addScaleBar("bottomleft", scaleBarOptions(maxWidth = 160)) |>
        htmlwidgets::onRender(
          "function(el, x, inputs) { TreeMap.init(this, inputs); }",
          data = list(ready = ns("ready"), click = ns("click"), box = ns("box"))
        )
    })

    output$caption <- renderUI(
      map_caption(layers$trees(), if (layers$shading()) shading()$metric)
    )

    # ---- Layers ----
    observe({
      req(input$ready)
      draw_basemap(proxy, layers$basemap())
    })
    observe({
      req(input$ready)
      draw_boundaries(proxy, db, state$hood(), layers$boundaries())
    })
    observe({
      req(input$ready)
      clearGroup(proxy, "shading")
      if (layers$shading()) draw_shading(proxy, db, shading(), style$shading_opacity())
    })
    observe({
      req(input$ready)
      session$sendCustomMessage("paint-trees", tree_message(
        db$trees, style$trees(), layers$trees(), filters$shown(), selected()
      ))
    })
    observe({
      req(input$ready)
      draw_highlight(proxy, db, state$item())
    })

    observeEvent(state$camera$get(), {
      target <- state$camera$get()
      motion <- list(duration = .6)
      if (!is.null(target$tree)) {
        tree <- db$trees[target$tree, ]
        flyTo(proxy, tree$lng, tree$lat, zoom = 18, options = motion)
      } else {
        bounds <- target$bounds
        flyToBounds(
          proxy, bounds[1], bounds[2], bounds[3], bounds[4],
          options = c(motion, list(paddingTopLeft = MAP_PADDING))
        )
      }
    })

    # ---- Clicks and drag boxes ----
    observeEvent(input$click, {
      click <- input$click
      if (click$tree >= 0) {
        return(identify_item(state, "tree", click$tree + 1)) # the browser counts from zero
      }
      hexes_visible <- layers$shading() && shading()$unit == "hex"
      area <- find_area(db, click$lng, click$lat, if (hexes_visible) state$hood())
      if (is.null(area)) {
        state$item(NULL)
      } else {
        identify_item(state, area$kind, area$index)
      }
    })
    observeEvent(input$box, {
      boxed <- filters$shown() & in_box(db$trees, input$box)
      if (any(boxed)) {
        state$selection(boxed)
        state$item(NULL) # the panel describes the selection instead
        state$tab$send("details")
      } else {
        state$selection(NULL)
        showNotification("No visible street trees in that box.", duration = 3)
      }
    })
  })
}

# Says which trees the map is showing: the two sources count very different things. NULL
# when it shows neither. `shading_metric` is NULL when the shading is off.
map_caption <- function(trees_on, shading_metric = NULL) {
  caption <- function(title, detail) div(id = "caption", tags$b(title), detail)
  shows_canopy <- identical(shading_metric, "canopy")

  if (!trees_on && is.null(shading_metric)) {
    NULL
  } else if (identical(shading_metric, "low_income")) {
    caption(
      "Lower-income households",
      "Under 80% of the area's median family income, census survey 2018 to 2022."
    )
  } else if (shows_canopy && trees_on) {
    caption("Shading: all trees. Dots: street trees only", sprintf(
      "Canopy counts every tree from above, in %d. Dots are trees planted along roads.",
      CANOPY_YEAR
    ))
  } else if (shows_canopy) {
    caption(
      sprintf("Tree canopy in %d: all trees", CANOPY_YEAR),
      "Share of land shaded by any tree: on streets and in yards, parks and forests."
    )
  } else {
    caption(
      "Street trees only",
      "Trees planted along roads. Trees in forests, parks and yards are not counted."
    )
  }
}

# The message that paints the trees, or clears them when there is nothing to draw.
tree_message <- function(trees, options, layer_on, shown, selected) {
  if (!layer_on && is.null(selected)) {
    return(list(on = FALSE))
  }
  codes <- encode_trees(trees, options$style, visible = layer_on & shown, selected = selected)
  list(
    on = TRUE,
    codes = jsonlite::base64_enc(codes),
    colors = unname(TREE_STYLES[[options$style]]$colors),
    scale = options$scale,
    opacity = options$opacity
  )
}

draw_basemap <- function(map, key) {
  map <- clearGroup(map, "basemap")
  basemap <- BASEMAPS[[key]]
  if (is.null(basemap$url)) {
    return(map)
  }
  addTiles(
    map, basemap$url, basemap$credit,
    group = "basemap",
    options = tileOptions(className = basemap$class, maxZoom = 20, maxNativeZoom = 19)
  )
}

draw_outline <- function(map, data, group, color, weight, opacity = 1) {
  addPolygons(
    map,
    data = data, group = group, fill = FALSE, color = color, weight = weight,
    opacity = opacity, options = pathOptions(pane = group, interactive = FALSE)
  )
}

# `hood` is the one to emphasize, or NULL.
draw_boundaries <- function(map, db, hood, show_all) {
  map <- clearGroup(map, "boundaries")
  if (show_all) {
    map <- draw_outline(map, db$outlines_ll, "boundaries", "#55554f", .8, opacity = .7)
  }
  if (is.null(hood)) {
    return(map)
  }
  draw_outline(map, db$outlines_ll[hood], "boundaries", "#111111", 3)
}

draw_shading <- function(map, db, layer, opacity) {
  if (!length(layer$rows)) {
    return(map)
  }
  areas <- area_table(db, layer$unit, lonlat = TRUE)[layer$rows, ]
  unit_label <- METRICS[[layer$metric]]$unit_label %||% ""
  label <- paste0(
    areas$name, ": ", fmt_metric(layer$values, layer$metric),
    ifelse(is.na(layer$values), "", unit_label)
  )
  if (layer$unit == "hood") {
    business <- !db$hoods$is_residential[layer$rows]
    label[business] <- paste0(areas$name[business], ": ", tolower(NOT_RESIDENTIAL))
  }
  addPolygons(
    map,
    data = areas, group = "shading", label = label,
    fillColor = layer$colors, fillOpacity = opacity, color = "white", weight = .6, opacity = .8,
    options = pathOptions(pane = "shading"),
    highlightOptions = highlightOptions(color = "#111111", weight = 2)
  )
}

draw_highlight <- function(map, db, item) {
  map <- clearGroup(map, "highlight")
  if (is.null(item)) {
    return(map)
  }
  if (item$kind != "tree") {
    area <- if (item$kind == "hood") db$outlines_ll[item$index] else db$hexes_ll[item$index, ]
    return(draw_outline(map, area, "highlight", HIGHLIGHT_COLOR, 3))
  }
  tree <- db$trees[item$index, ]
  addCircleMarkers(
    map, tree$lng, tree$lat,
    group = "highlight", radius = 11, fill = FALSE, color = HIGHLIGHT_COLOR, weight = 3,
    opacity = 1, options = pathOptions(pane = "highlight", interactive = FALSE)
  )
}
