# Calculations behind the map, panels and report. Pure functions: no reactivity, no globals
# beyond the constants in config.R.

# ---- Choosing trees -----------------------------------------------------------

# Logical vector of the trees meeting every criterion. An empty `species` means all;
# an empty category list means none, as with unticked checkboxes.
match_trees <- function(trees, criteria) {
  keep <- rep(TRUE, nrow(trees))
  if (length(criteria$species)) {
    keep <- keep & trees$species %in% criteria$species
  }
  for (field in names(FILTER_FIELDS)) {
    if (length(criteria[[field]]) < nlevels(trees[[field]])) {
      keep <- keep & trees[[field]] %in% criteria[[field]]
    }
  }
  limits <- criteria$diameter
  if (limits[1] > DIAMETER_RANGE[1] || limits[2] < DIAMETER_RANGE[2]) {
    keep <- keep & trees$diameter >= limits[1] & trees$diameter <= limits[2]
  }
  keep
}

in_box <- function(trees, box) {
  trees$lng >= box$west & trees$lng <= box$east &
    trees$lat >= box$south & trees$lat <= box$north
}

# ---- Street trees layer ---------------------------------------------------------

# Position of each tree's value in the style's color vector.
tree_classes <- function(trees, style) {
  spec <- TREE_STYLES[[style]]
  if (is.null(spec$column)) {
    return(rep(1L, nrow(trees)))
  }
  match(as.character(trees[[spec$column]]), names(spec$colors))
}

TREE_SELECTED <- 254L
TREE_HIDDEN <- 255L

# One byte per tree for the browser: a zero-based color class, or one of the codes above.
encode_trees <- function(trees, style, visible, selected = NULL) {
  codes <- tree_classes(trees, style) - 1L
  codes[!visible] <- TREE_HIDDEN
  if (!is.null(selected)) codes[selected] <- TREE_SELECTED
  as.raw(codes)
}

# ---- Shading layer --------------------------------------------------------------

sum_by <- function(x, group, n_groups) {
  ok <- !is.na(group)
  totals <- rowsum(as.numeric(x[ok]), group[ok])
  out <- numeric(n_groups)
  out[as.integer(rownames(totals))] <- totals[, 1]
  out
}

# A metric for every area of a unit, from the trees flagged in `keep`.
area_values <- function(db, metric, unit, keep) {
  spec <- METRICS[[metric]]
  areas <- area_table(db, unit)
  if (!is.null(spec$hood_field)) {
    return(if (unit == "hood") areas[[spec$hood_field]] else rep(NA_real_, nrow(areas)))
  }
  trees <- db$trees
  group <- trees[[unit]][keep]
  n <- tabulate(group, nrow(areas))

  if (metric == "count") {
    return(n)
  }
  if (metric == "density") {
    density <- n / areas$acres
    if (unit == "hex") density[areas$acres < MIN_HEX_ACRES] <- NA
    return(density)
  }
  value <- spec$scale * sum_by(trees[[spec$column]][keep], group, nrow(areas)) / n
  value[n < spec$min_trees] <- NA
  value
}

# Colors per area and a legend, using the class modes of a graduated QGIS layer.
classify_values <- function(values, metric, mode = "fisher", n_classes = 5, ramp = "Greens") {
  known <- values[!is.na(values)]
  n_unique <- length(unique(known))
  if (n_unique == 0) {
    return(list(colors = rep(NO_DATA_COLOR, length(values)), legend = NULL))
  }

  breaks <- if (n_unique < 3) {
    unique(range(known))
  } else {
    intervals <- classInt::classIntervals(
      known, min(n_classes, n_unique - 1),
      style = mode, warnLargeN = FALSE
    )
    unique(intervals$brks)
  }

  spec <- METRICS[[metric]]
  if (length(breaks) <= 2) {
    palette <- utils::tail(RAMPS[[ramp]], 1)
    class <- ifelse(is.na(values), NA, 1L)
  } else {
    palette <- grDevices::colorRampPalette(RAMPS[[ramp]])(length(breaks) - 1)
    class <- findInterval(values, breaks, all.inside = TRUE)
  }
  label <- if (length(breaks) == 1) {
    fmt(breaks, spec$digits)
  } else {
    paste(fmt(utils::head(breaks, -1), spec$digits), "to", fmt(breaks[-1], spec$digits))
  }

  list(
    colors = ifelse(is.na(class), NO_DATA_COLOR, palette[class]),
    legend = data.frame(color = palette, label = paste0(label, spec$suffix))
  )
}

# The shading layer for a set of style options: values, colors and legend. `rows` are the
# areas it covers: every neighborhood, or the hexagons of one. Neighborhoods that are not
# residential have no value. With no neighborhood chosen there are no hexagons to show, so
# the neighborhoods are shaded instead.
shading_layer <- function(db, options, keep, hood = NULL) {
  if (is.null(hood)) options$unit <- "hood"
  values <- area_values(db, options$metric, options$unit, keep)
  if (options$unit == "hood") values[!db$hoods$is_residential] <- NA
  rows <- if (options$unit == "hex") which(db$hexes$hood == hood) else seq_along(values)
  classes <- classify_values(
    values[rows], options$metric, options$mode, options$n_classes, options$ramp
  )
  c(
    list(rows = rows, values = values[rows], unit = options$unit, metric = options$metric),
    classes
  )
}

# The area containing a point, or NULL: a hexagon of `hex_hood` if given, else a neighborhood.
find_area <- function(db, lng, lat, hex_hood = NULL) {
  point <- sf::st_sfc(sf::st_point(c(lng, lat)), crs = CRS_LONLAT)
  point <- sf::st_transform(point, CRS_FEET)
  first_containing <- function(areas) areas$id[sf::st_intersects(point, areas)[[1]]][1]

  if (!is.null(hex_hood)) {
    hex <- first_containing(db$hexes[db$hexes$hood == hex_hood, ])
    if (!is.na(hex)) {
      return(list(kind = "hex", index = hex))
    }
  }
  hood <- first_containing(db$hoods)
  if (!is.na(hood)) list(kind = "hood", index = hood)
}

# ---- Ranking and summaries --------------------------------------------------------

# Residential neighborhoods in order, for each of RANKING_BASES.
rank_neighborhoods <- function(hoods) {
  rank_by <- function(value, tier = NULL) {
    rank_lowest(hoods$name, value, hoods$is_residential, tier)
  }
  list(
    # The city's tiers weigh canopy and income together; canopy orders each tier.
    need = rank_by(hoods$canopy, tier = hoods$priority),
    canopy = rank_by(hoods$canopy),
    street = rank_by(hoods$n_trees / hoods$acres),
    planted = rank_by(hoods$n_trees / hoods$planted)
  )
}

# Areas from the lowest value up, within tiers if given. Ties share a rank.
rank_lowest <- function(name, value, ranked = rep(TRUE, length(name)), tier = NULL) {
  table <- data.frame(id = seq_along(name), name = name, value = value, tier = tier %||% 1L)
  table <- table[ranked & is.finite(value), ]
  table <- table[order(table$tier, table$value), ]
  table$rank <- match(
    paste(table$tier, table$value), paste(table$tier, table$value)
  )
  rownames(table) <- NULL
  list(table = table, n = nrow(table), median = stats::median(table$value))
}

# One area's row in a ranking, or NULL if it is not ranked.
standing_of <- function(ranking, id) {
  row <- match(id, ranking$table$id)
  if (!is.na(row)) as.list(ranking$table[row, ])
}

# "56% below the median", or "about the median" within 5%.
compare_to_median <- function(value, median) {
  percent <- round(100 * (value / median - 1))
  if (abs(percent) <= 5) {
    return("about the median")
  }
  sprintf("%s%% %s the median", fmt(abs(percent)), if (percent < 0) "below" else "above")
}

# Percentage of trees at each level of a factor.
level_shares <- function(x) {
  stats::setNames(100 * tabulate(x, nlevels(x)) / length(x), levels(x))
}

# Identified kinds only: dead trees are recorded as "Unknown".
count_species <- function(species) {
  counts <- table(droplevels(species[species != "Unknown"]))
  sort(counts, decreasing = TRUE)
}
