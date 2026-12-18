# State shared between modules.

# A message that fires every time it is sent, even when the value has not changed
# (choosing the same saved view twice should apply it twice).
signal <- function() {
  current <- reactiveVal(NULL)
  n_sent <- 0
  list(
    send = function(value) {
      n_sent <<- n_sent + 1
      current(list(value = value, n = n_sent))
    },
    get = function() current()$value
  )
}

# `hood` is the neighborhood to start on.
new_state <- function(hood) {
  list(
    hood = reactiveVal(hood), # the neighborhood every panel describes; NULL for all Portland
    item = reactiveVal(NULL), # identified feature: list(kind = "tree"|"hood"|"hex", index)
    selection = reactiveVal(NULL), # logical over all trees, or NULL for no selection
    view = signal(), # name of a saved view, see VIEWS
    tab = signal(), # analysis tab to open
    camera = signal() # list(bounds, extent) or list(tree) for the map to fly to
  )
}

# Outlines a feature on the map. A neighborhood also becomes the one every panel describes.
# The map does not move, and its layers stay as they are.
select_item <- function(state, kind, index) {
  index <- as.integer(index)
  state$item(list(kind = kind, index = index))
  if (kind == "hood") state$hood(index)
}

# Flies the map to the city or to the current neighborhood.
zoom_to <- function(state, db, extent) {
  state$camera$send(list(bounds = view_bounds(db, extent, state$hood()), extent = extent))
}

# Back to the whole city.
deselect_hood <- function(state, db) {
  state$item(NULL)
  state$hood(NULL)
  zoom_to(state, db, "city")
}

# Selects a feature and opens the Details tab on it.
identify_item <- function(state, kind, index) {
  select_item(state, kind, index)
  state$tab$send("details")
}
