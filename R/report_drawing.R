# Drawing primitives for the printed report. Base graphics, so the same code makes the
# preview, the PNG and the PDF. Positions are inches from the bottom-left of the page.

PAGE <- list(width = 11, height = 8.5)
MAP_FRAME <- list(left = .5, right = 7.1, bottom = .75, top = 6.95)

INK <- "#1e1e1c"
MUTED <- "#62625d"
RULE <- "#d5d5cf"
ACCENT <- "#1d7338"
ACCENT_LIGHT <- "#b9c9ba"

# Makes the whole page the plotting region, in inches.
set_page_canvas <- function(new_page = TRUE) {
  graphics::par(
    fig = c(0, 1, 0, 1), mar = rep(0, 4), new = !new_page, ps = 10, xaxs = "i", yaxs = "i"
  )
  graphics::plot.new()
  graphics::plot.window(c(0, PAGE$width), c(0, PAGE$height))
}

# `size` is in points; `align` runs from 0 (left) to 1 (right).
draw_text <- function(x, y, label, size = 9, color = INK, bold = FALSE, align = 0) {
  graphics::text(
    x, y, label,
    cex = size / 10, col = color, font = if (bold) 2 else 1, adj = c(align, 0), xpd = NA
  )
}

# Draws wrapped text and returns the y position below it, like the blocks that follow.
draw_paragraph <- function(x, y, label, width, size = 9.5, leading = .185) {
  line <- ""
  for (word in strsplit(label, " ")[[1]]) {
    longer <- trimws(paste(line, word))
    if (graphics::strwidth(longer, cex = size / 10) > width) {
      draw_text(x, y, line, size)
      y <- y - leading
      line <- word
    } else {
      line <- longer
    }
  }
  draw_text(x, y, line, size)
  y - leading
}

draw_legend <- function(x, y, title, colors, labels, points = FALSE, shapes = 19) {
  draw_text(x, y, title, 10, bold = TRUE)
  y <- y - .25
  shapes <- rep_len(shapes, length(colors))
  for (i in seq_along(colors)) {
    if (points) {
      graphics::points(x + .09, y + .045, pch = shapes[i], col = colors[i], cex = 1.1)
    } else {
      graphics::rect(x, y - .03, x + .24, y + .12, col = colors[i], border = NA)
    }
    draw_text(x + .34, y, labels[i])
    y <- y - .21
  }
  y
}

# Horizontal bars. `reference` adds a tick per bar for the citywide value.
draw_bars <- function(x, y, title, labels, values, text, reference = NULL, note = NULL) {
  label_width <- 1.45
  bar_width <- 1.1
  max_value <- max(values, reference)

  draw_text(x, y, title, 10, bold = TRUE)
  y <- y - .1
  if (!is.null(note)) {
    draw_text(x, y - .14, note, 8, MUTED)
    y <- y - .18
  }
  for (i in seq_along(values)) {
    y <- y - .22
    left <- x + label_width
    right <- left + bar_width * values[i] / max_value
    draw_text(x, y, labels[i], 8.5)
    graphics::rect(left, y - .01, right, y + .11, col = ACCENT, border = NA)
    if (!is.null(reference)) {
      tick <- left + bar_width * reference[i] / max_value
      graphics::segments(tick, y - .04, tick, y + .14, col = INK, lwd = 1.6, lend = 1)
      right <- max(right, tick)
    }
    draw_text(right + .06, y, text[i], 8.5)
  }
  y - .34
}

# Every neighborhood as one thin bar, from the sparsest, with one picked out.
draw_rank_strip <- function(x, y, title, ranking, hood, suffix = "", width = 3.05,
                            height = .62) {
  table <- ranking$table
  slot <- width / nrow(table)
  base <- y - .22 - height
  left <- x + (seq_len(nrow(table)) - 1) * slot
  scale <- height / max(table$value)
  median <- base + scale * ranking$median
  is_hood <- table$id == hood

  draw_text(x, y, title, 10, bold = TRUE)
  graphics::rect(
    left, base, left + slot * .72, base + scale * table$value,
    col = ifelse(is_hood, ACCENT, ACCENT_LIGHT), border = NA
  )
  graphics::segments(x, median, x + width, median, col = INK, lwd = .7)
  draw_text(x, median + .05, paste0("Median ", fmt(ranking$median, 1), suffix), 8, MUTED)
  if (any(is_hood)) {
    place <- standing_of(ranking, hood)
    label <- sprintf(
      "%s %s%s (%s)", place$name, fmt(place$value, 1), suffix, lowest(place$rank)
    )
    room <- graphics::strwidth(label, cex = .85, font = 2) / 2
    label_x <- min(max(left[is_hood] + slot * .36, x + room), x + width - room)
    draw_text(label_x, base - .15, label, 8.5, ACCENT, bold = TRUE, align = .5)
  }
  base - .47
}

# ---- Map -------------------------------------------------------------------------

# Ground covered by the map frame, centered on an area.
map_window <- function(area) {
  width <- MAP_FRAME$right - MAP_FRAME$left
  height <- MAP_FRAME$top - MAP_FRAME$bottom
  bounds <- sf::st_bbox(area)
  x_range <- bounds[c("xmin", "xmax")]
  y_range <- bounds[c("ymin", "ymax")]
  feet_per_inch <- 1.08 * max(diff(x_range) / width, diff(y_range) / height)
  list(
    x = mean(x_range) + c(-.5, .5) * width * feet_per_inch,
    y = mean(y_range) + c(-.5, .5) * height * feet_per_inch,
    feet_per_inch = feet_per_inch
  )
}

# Base map of the city or of one neighborhood. `draw_layer` is called in map coordinates,
# above the ground fill.
draw_map <- function(db, hood, draw_layer, extent = c("hood", "city")) {
  extent <- match.arg(extent)
  areas <- sf::st_geometry(db$hoods)
  window <- map_window(if (extent == "city") areas else areas[hood])
  frame <- sf::st_as_sfc(sf::st_bbox(
    c(xmin = window$x[1], ymin = window$y[1], xmax = window$x[2], ymax = window$y[2]),
    crs = sf::st_crs(areas)
  ))

  graphics::par(
    fig = c(
      MAP_FRAME$left / PAGE$width, MAP_FRAME$right / PAGE$width,
      MAP_FRAME$bottom / PAGE$height, MAP_FRAME$top / PAGE$height
    ),
    mar = rep(0, 4), new = TRUE
  )
  graphics::plot.new()
  graphics::plot.window(window$x, window$y)
  draw_frame <- function(...) {
    graphics::rect(window$x[1], window$y[1], window$x[2], window$y[2], ...)
  }

  draw_frame(col = "#f4f4f0", border = NA)
  in_view <- which(lengths(sf::st_intersects(areas, frame)) > 0)
  plot(areas[in_view], add = TRUE, col = "#e9e9e4", border = "white", lwd = 1.2)
  plot(areas[hood], add = TRUE, col = "#fbfbf9", border = NA)
  draw_layer()
  plot(db$outlines[hood], add = TRUE, border = INK, lwd = 1.3)
  for (i in if (extent == "hood") setdiff(in_view, hood)) {
    draw_area_label(db$hoods$name[i], areas[i], frame, window)
  }
  draw_frame(border = "#8d8d87", lwd = .8)

  set_page_canvas(new_page = FALSE)
  draw_scale_bar(window$feet_per_inch)
  draw_north_arrow()
}

# Names a neighboring area, if enough of it is in the frame to hold the name.
draw_area_label <- function(name, area, frame, window, min_share = .03) {
  visible <- suppressWarnings(sf::st_intersection(area, frame))
  share <- sum(as.numeric(sf::st_area(visible))) / as.numeric(sf::st_area(frame))
  if (share < min_share) {
    return(invisible())
  }
  at <- sf::st_coordinates(sf::st_point_on_surface(visible))
  room <- graphics::strwidth(name, cex = .8) / 2 + .1 * window$feet_per_inch
  x <- min(max(at[1], window$x[1] + room), window$x[2] - room)
  graphics::text(x, at[2], name, cex = .8, col = MUTED, font = 3)
}

SCALE_BARS <- c(
  "500 ft" = 500, "1/4 mile" = 1320, "1/2 mile" = 2640, "1 mile" = 5280, "2 miles" = 10560
)

# The longest of SCALE_BARS that stays under an inch and a half.
draw_scale_bar <- function(feet_per_inch) {
  widths <- SCALE_BARS / feet_per_inch
  width <- max(widths[widths < 1.5], widths[1])
  label <- names(widths)[widths == width]
  x <- MAP_FRAME$left + .2
  y <- MAP_FRAME$bottom + .2
  graphics::rect(x - .1, y - .1, x + width + .55, y + .3, col = "#ffffffdd", border = NA)
  graphics::rect(
    x + c(0, width / 2), y, x + c(width / 2, width), y + .06,
    col = c(INK, "white"), border = INK, lwd = .6
  )
  draw_text(x, y + .12, "0", 7.5)
  draw_text(x + width, y + .12, label, 7.5, align = .5)
}

draw_north_arrow <- function() {
  x <- MAP_FRAME$right - .3
  y <- MAP_FRAME$top - .62
  graphics::polygon(
    x + c(-.1, 0, .1, 0), y + c(0, .34, 0, .08),
    col = INK, border = NA
  )
  draw_text(x, y + .38, "N", 9, bold = TRUE, align = .5)
}
