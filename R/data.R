# Loading the prepared data. data-raw/prep.R writes the files.

# Everything the app reads, as one list:
#   trees           one row per street tree; `hood` and `hex` index the area tables
#   hoods, hexes    areas in feet, for areas and print; `*_ll` are the web map copies
#   outlines        outer edge of each neighborhood, without its lakes and sloughs
#   ranking         neighborhoods from sparsest, for each of RANKING_BASES
#   photos          openly licensed photos of each kind of tree, see data-raw/photos.R
#   most_in_need    row of the neighborhood the app opens on
#   planted_share   share of each neighborhood's land near a street tree, and its median
load_app_data <- function(dir = "data") {
  loadNamespace("sf") # so that subsetting the area tables keeps them spatial
  trees <- add_tree_fields(readRDS(file.path(dir, "trees.rds")))
  areas <- readRDS(file.path(dir, "hoods.rds"))
  hoods <- areas$ft
  hoods$is_residential <- hoods$residential_share >= MIN_RESIDENTIAL_SHARE
  hoods$n_trees <- tabulate(trees$hood, nrow(hoods))
  ranking <- rank_neighborhoods(hoods)
  planted_share <- hoods$planted / hoods$acres

  list(
    trees = trees,
    hoods = hoods,
    hoods_ll = areas$ll,
    outlines = areas$outline_ft,
    outlines_ll = areas$outline_ll,
    hexes = areas$hex_ft,
    hexes_ll = areas$hex_ll,
    ranking = ranking,
    photos = readRDS(file.path(dir, "photos.rds")),
    most_in_need = ranking$need$table$id[1],
    planted_share = planted_share,
    median_planted_share = stats::median(planted_share[hoods$is_residential])
  )
}

add_tree_fields <- function(trees) {
  trees$diameter_class <- cut(
    trees$diameter,
    breaks = c(DIAMETER_CLASSES, Inf), labels = names(DIAMETER_CLASSES), right = FALSE
  )
  trees$is_poor <- trees$condition %in% c("Poor", "Dead")
  trees$is_conifer <- trees$type %in% c("Coniferous evergreen", "Coniferous deciduous")
  trees$is_high_voltage <- trees$wires == "High voltage"
  trees
}

# The area table for a unit ("hood" or "hex"), in feet or lon/lat.
area_table <- function(db, unit, lonlat = FALSE) {
  switch(unit,
    hood = if (lonlat) db$hoods_ll else db$hoods,
    hex = if (lonlat) db$hexes_ll else db$hexes,
    stop("Unknown area unit: ", unit)
  )
}

# Bounding box of the city or of one neighborhood, as c(west, south, east, north).
view_bounds <- function(db, extent, hood = NULL) {
  shown <- switch(extent, city = db$hoods_ll, hood = db$hoods_ll[hood, ])
  unname(as.numeric(sf::st_bbox(shown)))
}
