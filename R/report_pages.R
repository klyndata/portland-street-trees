# The pages of the report. `options` holds the neighborhood's row, the page 1 title, the map
# shading options and the tree style; see mod_report_server().

REPORT_PAGES <- c(
  "Tree canopy and need" = 1,
  "Where the street trees are" = 2,
  "What is planted on the streets" = 3,
  "Street trees that need attention" = 4
)

SIDEBAR_X <- 7.45
SIDEBAR_WIDTH <- 3.05
REFERENCE_NOTE <- "Bar: this neighborhood. Black tick: all of Portland."

write_report_pdf <- function(file, db, options) {
  grDevices::pdf(file, PAGE$width, PAGE$height, title = options$title)
  on.exit(grDevices::dev.off())
  for (page in REPORT_PAGES) draw_report_page(page, db, options)
}

write_report_png <- function(file, page, db, options) {
  ragg::agg_png(file, PAGE$width, PAGE$height, units = "in", res = 200)
  on.exit(grDevices::dev.off())
  draw_report_page(page, db, options)
}

draw_report_page <- function(page, db, options) {
  draw <- switch(page,
    draw_canopy_page,
    draw_street_density_page,
    draw_planting_page,
    draw_attention_page
  )
  draw(db, options)
  invisible()
}

# What the figures on a page count, for the corner note and the source line.
PAGE_SUBJECTS <- list(
  canopy = list(
    title = "ALL TREES",
    note = c("Share of land shaded by any tree: on streets", "and in yards, parks and forests."),
    source = paste(
      "City of Portland: canopy from Metro's 2019 data, water left out;",
      "priority tiers of September 2025."
    )
  ),
  street = list(
    title = "STREET TREES ONLY",
    note = c("Trees planted along roads. Trees in forests,", "parks and yards are not counted."),
    source = "City of Portland Street Tree Inventory, active records."
  )
)

draw_page_frame <- function(page, trees, title, headline, subject = "street") {
  right <- PAGE$width - .5
  about <- PAGE_SUBJECTS[[subject]]
  source <- about$source
  if (subject == "street" && nrow(trees)) {
    surveyed <- unique(format(range(trees$date), "%B %Y"))
    source <- sprintf("%s Surveyed here %s.", source, paste(surveyed, collapse = " to "))
  }

  set_page_canvas()
  draw_text(.5, 7.8, title, 21, bold = TRUE)
  draw_text(.5, 7.4, headline, 12, MUTED)
  draw_text(right, 7.95, about$title, 9, ACCENT, bold = TRUE, align = 1)
  draw_text(right, 7.77, about$note[1], 8, MUTED, align = 1)
  draw_text(right, 7.62, about$note[2], 8, MUTED, align = 1)
  graphics::segments(.5, 7.2, right, 7.2, col = RULE)
  draw_text(.5, .4, paste("Data:", source), 7.5, MUTED)
  draw_text(
    right, .4, sprintf("Page %d of %d", page, length(REPORT_PAGES)), 7.5, MUTED,
    align = 1
  )
}

draw_headline_figure <- function(figure, meaning) {
  draw_text(SIDEBAR_X, 6.6, figure, 30, ACCENT, bold = TRUE)
  x <- SIDEBAR_X + graphics::strwidth(figure, cex = 3, font = 2) + .12
  draw_text(x, 6.6, meaning, 11, MUTED)
}

draw_canopy_page <- function(db, options) {
  hood <- options$hood
  area <- sf::st_drop_geometry(db$hoods)[hood, ]
  need <- db$ranking$need
  canopy <- db$ranking$canopy
  place <- standing_of(need, hood)
  layer <- shading_layer(
    db, utils::modifyList(options$shading, list(unit = "hood", metric = "canopy")), TRUE, hood
  )

  draw_page_frame(1, trees_in(db, hood), options$title, sprintf(
    "In %d, trees shaded %s of %s, against %s of the median neighborhood",
    CANOPY_YEAR, fmt_percent(area$canopy), area$name, fmt_percent(canopy$median)
  ), subject = "canopy")
  draw_map(db, hood, function() {
    plot(sf::st_geometry(db$hoods), add = TRUE, col = layer$colors, border = "white", lwd = .6)
  }, extent = "city")

  draw_headline_figure(fmt_percent(area$canopy), sprintf("tree canopy, %d", CANOPY_YEAR))
  y <- draw_paragraph(SIDEBAR_X, 6.28, sprintf(
    "%s %s. City priority %d of 3; %s of households are lower-income.",
    area$name,
    if (is.null(place)) {
      "is mostly business or industry, so it is not ranked"
    } else {
      sprintf("has the %s of %d residential neighborhoods", highest_need(place$rank), need$n)
    },
    area$priority, fmt_percent(area$low_income, 0)
  ), SIDEBAR_WIDTH)
  y <- draw_rank_strip(SIDEBAR_X, y - .12, "Tree canopy, every neighborhood", canopy, hood, "%")
  neediest <- utils::head(need$table, 7)
  y <- draw_bars(
    SIDEBAR_X, y, "Highest need, by tree canopy", neediest$name, neediest$value,
    fmt_percent(neediest$value)
  )
  draw_legend(
    SIDEBAR_X, y, paste("Map:", to_mid_sentence(METRICS$canopy$label)),
    c(layer$legend$color, NO_DATA_COLOR), c(layer$legend$label, NOT_RESIDENTIAL)
  )
}

draw_street_density_page <- function(db, options) {
  hood <- options$hood
  area <- sf::st_drop_geometry(db$hoods)[hood, ]
  trees <- trees_in(db, hood)
  street <- db$ranking$street
  density <- nrow(trees) / area$acres
  shading <- options$shading
  if (!is.null(METRICS[[shading$metric]]$hood_field)) shading$metric <- "density"
  layer <- shading_layer(db, utils::modifyList(shading, list(unit = "hex")), TRUE, hood)

  draw_page_frame(2, trees, paste("Street trees in", area$name), sprintf(
    "%s street trees per acre, %s of %s",
    fmt(density, 1), compare_to_median(density, street$median), fmt(street$median, 1)
  ))
  draw_map(db, hood, function() {
    plot(
      sf::st_geometry(db$hexes)[layer$rows],
      add = TRUE, col = layer$colors, border = "white", lwd = .25
    )
  })

  draw_headline_figure(fmt(density, 1), "street trees per acre")
  y <- draw_paragraph(SIDEBAR_X, 6.28, sprintf(
    "%s has %s street trees on %s acres of land.",
    area$name, fmt(nrow(trees)), fmt(area$acres)
  ), SIDEBAR_WIDTH)
  y <- draw_rank_strip(SIDEBAR_X, y - .12, "Street trees per acre of all land", street, hood)
  y <- draw_rank_strip(
    SIDEBAR_X, y, "Street trees per acre of land near them", db$ranking$planted, hood
  )
  y <- draw_paragraph(SIDEBAR_X, y + .08, sprintf(
    "%s of its land is near a street tree; the median is %s.",
    fmt_percent(100 * db$planted_share[hood], 0),
    fmt_percent(100 * db$median_planted_share, 0)
  ), SIDEBAR_WIDTH)
  y <- draw_legend(
    SIDEBAR_X, y - .14,
    paste("Map:", to_mid_sentence(METRICS[[layer$metric]]$label)),
    layer$legend$color, layer$legend$label
  )
  blank_note <- if (is.null(METRICS[[layer$metric]]$min_trees)) {
    "Blank: no street trees recorded."
  } else {
    "Gray: under 10 trees. Blank: none recorded."
  }
  draw_text(SIDEBAR_X, y, blank_note, 8, MUTED)
}

trees_in <- function(db, hood) db$trees[db$trees$hood == hood, ]

# Stands in for a page of tree details where the inventory has no trees.
draw_empty_page <- function(page, db, hood, title) {
  draw_page_frame(page, trees_in(db, hood), title, "No street trees are recorded here")
  draw_map(db, hood, function() NULL)
}

draw_planting_page <- function(db, options) {
  hood <- options$hood
  trees <- trees_in(db, hood)
  title <- paste("What is planted in", db$hoods$name[hood])
  if (!nrow(trees)) {
    return(draw_empty_page(3, db, hood, title))
  }
  style <- TREE_STYLES[[options$tree_style]]
  classes <- tree_classes(trees, options$tree_style)
  species <- count_species(trees$species)
  genera <- utils::head(sort(level_shares(trees$genus), decreasing = TRUE), 6)

  draw_page_frame(3, trees, title, sprintf(
    "%s kinds of street tree, led by %s",
    fmt(length(species)), to_mid_sentence(names(species)[1])
  ))
  draw_map(db, hood, function() {
    graphics::points(trees$x, trees$y, pch = 19, cex = .3, col = style$colors[classes])
  })

  counts <- tabulate(classes, length(style$colors))
  y <- draw_legend(
    SIDEBAR_X, 6.7, style$label, style$colors,
    sprintf("%s  (%s)", names(style$colors), fmt(counts)),
    points = TRUE
  )
  top <- utils::head(species, 8)
  y <- draw_bars(
    SIDEBAR_X, y - .12, "Most common street trees", names(top), as.numeric(top),
    fmt(as.numeric(top))
  )
  draw_bars(
    SIDEBAR_X, y, "Share by genus", sub("^Acer$", "Acer (maple)", names(genera)), genera,
    fmt_percent(genera, 0),
    reference = level_shares(db$trees$genus)[names(genera)], note = REFERENCE_NOTE
  )
}

draw_attention_page <- function(db, options) {
  hood <- options$hood
  trees <- trees_in(db, hood)
  title <- paste("Street trees that need attention in", db$hoods$name[hood])
  if (!nrow(trees)) {
    return(draw_empty_page(4, db, hood, title))
  }
  poor <- trees[trees$is_poor, ]
  # These will outgrow the wires above them.
  clashing <- trees[trees$is_high_voltage & trees$size == "Large", ]
  colors <- c(poor = "#d6336c", clashing = "#257de0", other = "#cfcfc8")

  draw_page_frame(4, trees, title, sprintf(
    "%s in poor condition or dead, and %s large-growing ones under high-voltage wires",
    fmt(nrow(poor)), fmt(nrow(clashing))
  ))
  draw_map(db, hood, function() {
    graphics::points(trees$x, trees$y, pch = 19, cex = .22, col = colors[["other"]])
    graphics::points(clashing$x, clashing$y, pch = 17, cex = .5, col = colors[["clashing"]])
    graphics::points(poor$x, poor$y, pch = 19, cex = .42, col = colors[["poor"]])
  })

  y <- draw_legend(
    SIDEBAR_X, 6.7, "Street trees to look at", colors,
    c(
      sprintf("Poor or dead (%s)", fmt(nrow(poor))),
      sprintf("Large-growing, high-voltage wires (%s)", fmt(nrow(clashing))),
      "All other street trees"
    ),
    points = TRUE, shapes = c(19, 17, 19)
  )
  condition <- level_shares(trees$condition)
  y <- draw_bars(
    SIDEBAR_X, y - .17, "Condition", names(condition), condition, fmt_percent(condition),
    reference = level_shares(db$trees$condition), note = REFERENCE_NOTE
  )
  worst <- worst_species(trees)
  if (length(worst)) {
    draw_bars(
      SIDEBAR_X, y, "Most often poor or dead", names(worst), worst, fmt_percent(worst, 0),
      note = "Share of each kind with at least 50 trees."
    )
  }
}

# Kinds with the highest percentage in poor condition or dead.
worst_species <- function(trees, min_trees = 50, n = 7) {
  counts <- count_species(trees$species)
  common <- names(counts)[counts >= min_trees]
  percent <- vapply(
    common, function(name) 100 * mean(trees$is_poor[trees$species == name]), numeric(1)
  )
  utils::head(sort(percent, decreasing = TRUE), n)
}
