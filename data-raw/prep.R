# Turns City of Portland data into the files the app loads:
#   data/trees.rds   one row per street tree
#   data/hoods.rds   neighborhoods with their tree canopy, and the hexagons inside them
#   www/trees.bin    tree positions for the browser
#
# Run from the app folder: Rscript data-raw/prep.R [folder with the tree inventory]
# The city's canopy, priority and zoning layers are downloaded the first time, then kept
# in the folder data-raw/source.

library(sf)
source("R/config.R")

CANOPY_FILE <- "data-raw/source/neighborhood_canopy.geojson"
CANOPY_URL <- paste0(
  "https://services.arcgis.com/quVN97tn06YNGj9s/arcgis/rest/services/",
  "CAN_PRIORITY_NHOOD/FeatureServer/71/query?where=1%3D1&outSR=4326&geometryPrecision=6",
  "&outFields=NAME,Priority,AREA_ACRES,canopy_cover,PERCENTAGE&f=geojson"
)
PRIORITY_FILE <- "data-raw/source/neighborhood_priority.json"
PRIORITY_URL <- paste0(
  "https://www.portlandmaps.com/arcgis/rest/services/Public/Parks_UF_Priority_Neighborhoods/",
  "MapServer/0/query?where=1%3D1&outFields=*&returnGeometry=false&f=json"
)
ZONING_FILE <- "data-raw/source/zoning.rds"
ZONING_URL <- paste0(
  "https://www.portlandmaps.com/arcgis/rest/services/Public/Zoning/MapServer/0/query",
  "?where=1%%3D1&outFields=ZONE&orderByFields=OBJECTID&outSR=4326&geometryPrecision=6&f=geojson",
  "&resultOffset=%d&resultRecordCount=%d"
)
SQUARE_FEET_PER_ACRE <- 43560
HEX_FEET <- 500

main <- function(source_dir = "~/Downloads") {
  inventory <- st_read(
    file.path(source_dir, "Street_Tree_Inventory_-_Active_Records.geojson"),
    quiet = TRUE
  )
  points <- st_transform(st_geometry(inventory), CRS_FEET)

  hoods <- build_neighborhoods(read_canopy(), read_priority())
  hoods$residential_share <- residential_share(hoods, read_zoning())
  trees <- build_trees(inventory, points)
  trees$hood <- match(neighborhood_name(inventory$Neighborhood), hoods$name)
  stopifnot("A tree's neighborhood is missing from the canopy layer" = !anyNA(trees$hood))

  hexes <- build_hexes(hoods, points, trees$hood)
  trees$hex <- hexes$of_tree
  hexes <- hexes$areas
  hoods$planted <- as.numeric(tapply(hexes$acres, factor(hexes$hood, hoods$id), sum))
  hoods$planted[is.na(hoods$planted)] <- 0

  outlines <- outer_edges(st_geometry(hoods))

  saveRDS(trees, "data/trees.rds")
  saveRDS(
    list(
      ft = hoods,
      ll = st_transform(st_cast(st_simplify(hoods, dTolerance = 25), "MULTIPOLYGON"), CRS_LONLAT),
      outline_ft = outlines,
      outline_ll = st_transform(st_simplify(outlines, dTolerance = 25), CRS_LONLAT),
      hex_ft = hexes,
      hex_ll = st_transform(hexes, CRS_LONLAT)
    ),
    "data/hoods.rds"
  )
  write_browser_file(trees, "www/trees.bin")
  message(sprintf("%d trees, %d neighborhoods, %d hexagons", nrow(trees), nrow(hoods), nrow(hexes)))
}

first_hit <- function(hits) {
  vapply(hits, function(i) if (length(i)) i[1] else NA_integer_, integer(1))
}

acres <- function(x) as.numeric(st_area(x)) / SQUARE_FEET_PER_ACRE

# ---- Neighborhoods ---------------------------------------------------------------

download_once <- function(url, file) {
  if (!file.exists(file)) {
    dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
    utils::download.file(url, file, mode = "wb")
  }
  file
}

read_canopy <- function() st_read(download_once(CANOPY_URL, CANOPY_FILE), quiet = TRUE)

# The city's priority tiers, 1 (highest) to 3, and the income data behind them.
read_priority <- function() {
  rows <- jsonlite::fromJSON(download_once(PRIORITY_URL, PRIORITY_FILE))$features$attributes
  data.frame(
    name = neighborhood_name(rows$NAME),
    priority = as.integer(sub("Priority ", "", rows$Priority_2024)),
    low_income = 100 * rows$Percent_under_80pctMFI
  )
}

# The city's zones, which its server hands out a page at a time.
read_zoning <- function(page_size = 2000) {
  if (file.exists(ZONING_FILE)) {
    return(readRDS(ZONING_FILE))
  }
  pages <- list()
  repeat {
    url <- sprintf(ZONING_URL, length(pages) * page_size, page_size)
    page <- st_read(url, quiet = TRUE)
    pages[[length(pages) + 1]] <- page["ZONE"]
    if (nrow(page) < page_size) break
  }
  zones <- do.call(rbind, pages)
  saveRDS(zones, ZONING_FILE)
  zones
}

# Percent of each neighborhood's land zoned residential: single- and multi-dwelling zones,
# manufactured home parks, and residential farm and forest. Central Residential (RX) is left
# out: it is a downtown zone that also allows offices and shops.
residential_share <- function(hoods, zones) {
  homes <- zones[grepl("^(R[0-9]|RM|RF)", zones$ZONE), ]
  homes <- st_union(st_make_valid(st_transform(st_geometry(homes), CRS_FEET)))
  vapply(seq_len(nrow(hoods)), function(i) {
    shape <- st_geometry(hoods)[i]
    100 * sum(acres(st_intersection(shape, homes))) / acres(shape)
  }, numeric(1))
}

# One row per neighborhood, from the city's canopy layer. Its shapes leave out water.
# PERCENTAGE is canopy in 2019 and canopy_cover is 2014, as labeled in the city's own map.
build_neighborhoods <- function(canopy, priority) {
  shapes <- repair_polygons(st_transform(st_geometry(canopy), CRS_FEET))
  hoods <- st_sf(
    name = neighborhood_name(canopy$NAME),
    acres = canopy$AREA_ACRES,
    canopy = canopy$PERCENTAGE,
    canopy_2014 = canopy$canopy_cover,
    geometry = shapes
  )
  from <- match(hoods$name, priority$name)
  stopifnot("A neighborhood has no city priority" = !anyNA(from))
  hoods$priority <- priority$priority[from]
  hoods$low_income <- priority$low_income[from]
  hoods <- hoods[order(hoods$name), ]
  hoods$id <- seq_len(nrow(hoods))
  stopifnot(!anyDuplicated(hoods$name), !anyNA(hoods$canopy))
  hoods
}

# Valid multipolygons, one per input shape, without the stray lines repairs can leave. The
# city's file stores lakes as separate rings inside the land: "valid_linework" keeps them as
# holes, where the default method would fill them in.
repair_polygons <- function(shapes) {
  repaired <- lapply(seq_along(shapes), function(i) {
    valid <- st_make_valid(shapes[i], geos_method = "valid_linework")
    st_cast(st_union(st_collection_extract(valid, "POLYGON")), "MULTIPOLYGON")
  })
  do.call(c, repaired)
}

# Closes waterways up to 400 feet wide and fills every lake, leaving the outer edges.
outer_edges <- function(shapes, reach = 200) {
  grown <- st_sf(id = seq_along(shapes), geometry = st_buffer(shapes, reach))
  grown <- st_cast(grown, "MULTIPOLYGON")
  parts <- suppressWarnings(st_cast(grown, "POLYGON"))
  filled <- st_sfc(lapply(st_geometry(parts), function(part) st_polygon(part[1])), crs = CRS_FEET)
  whole <- lapply(split(filled, parts$id), function(part) st_buffer(st_union(part), -reach))
  do.call(c, unname(whole))
}

# "ST. JOHNS" to "St. Johns".
neighborhood_name <- function(x) {
  x <- gsub("/ ", "/", x, fixed = TRUE)
  name <- gsub("(^|[ /-])([a-z])", "\\1\\U\\2", tolower(x), perl = TRUE)
  ifelse(x == "PDX", "Portland Airport (PDX)", name)
}

# The 500-foot hexagons holding a street tree, for every neighborhood, and the row of the
# hexagon each tree falls in. Hexagons are cut at the neighborhood's edge.
build_hexes <- function(hoods, points, tree_hood) {
  of_tree <- rep(NA_integer_, length(points))
  areas <- list()
  n_so_far <- 0L
  for (i in hoods$id) {
    own <- which(tree_hood == i)
    if (!length(own)) next
    shape <- st_geometry(hoods)[i]
    cells <- st_make_grid(shape, cellsize = HEX_FEET, square = FALSE)
    hex <- first_hit(st_intersects(points[own], cells))
    used <- sort(unique(hex))
    of_tree[own] <- n_so_far + match(hex, used)
    areas[[length(areas) + 1]] <- st_sf(
      hood = i,
      name = sprintf("%s, hexagon %d", hoods$name[i], seq_along(used)),
      geometry = st_cast(
        st_collection_extract(st_intersection(cells[used], shape), "POLYGON"), "MULTIPOLYGON"
      )
    )
    n_so_far <- n_so_far + length(used)
  }
  areas <- do.call(rbind, areas)
  areas$id <- seq_len(nrow(areas))
  areas$acres <- acres(areas)
  stopifnot(nrow(areas) == n_so_far, !anyNA(of_tree))
  list(areas = areas, of_tree = of_tree)
}

# ---- Trees -----------------------------------------------------------------------

build_trees <- function(inventory, points) {
  species <- split_species(inventory$SPECIES)
  wires <- c("high voltage" = "High voltage", "other" = "Other wires", "none" = "None")
  type <- ifelse(is.na(inventory$FUNCTIONAL_TYPE), "Unknown", inventory$FUNCTIONAL_TYPE)
  feet <- st_coordinates(points)
  lonlat <- st_coordinates(inventory)

  trees <- data.frame(
    id = inventory$OBJECTID,
    species = factor(species$common),
    latin = factor(species$latin),
    genus = factor(sub(" .*", "", inventory$SPECIES)),
    type = factor(type, names(TREE_STYLES$type$colors)),
    condition = factor(inventory$Condition, names(TREE_STYLES$condition$colors)),
    size = factor(inventory$MATURE_SIZE, names(TREE_STYLES$size$colors)),
    diameter = round(inventory$DIAMETER, 1),
    wires = factor(wires[tolower(inventory$Wires)], names(TREE_STYLES$wires$colors)),
    site = factor(inventory$Site_Type),
    width = round(inventory$Site_Width, 1),
    address = sub(", PORTLAND.*$", "", inventory$Address),
    date = as.Date(inventory$Date_Inventoried, tz = "UTC"),
    x = feet[, 1], y = feet[, 2],
    lng = lonlat[, 1], lat = lonlat[, 2]
  )
  stopifnot(
    "The inventory has category values the app does not know" =
      !anyNA(trees[c("type", "condition", "size", "wires")])
  )
  trees
}

# "Acer rubrum - red maple" to its Latin and common names.
split_species <- function(x) {
  has_common <- grepl(" - ", x, fixed = TRUE)
  latin <- ifelse(has_common, sub(" - .*$", "", x), x)
  common <- ifelse(has_common, sub("^.*? - ", "", x, perl = TRUE), x)
  common <- ifelse(common == "", latin, common) # "Thuja spp. - " has no common name
  substr(common, 1, 1) <- toupper(substr(common, 1, 1))
  list(latin = latin, common = common)
}

# ---- Browser file ------------------------------------------------------------------

# Web Mercator positions as uint32 fractions of the map square, all x then all y, then
# trunk diameters in tenths of an inch as uint16. Read by www/js/tree-map.js.
write_browser_file <- function(trees, path) {
  x <- (trees$lng + 180) / 360
  sin_lat <- sin(trees$lat * pi / 180)
  y <- .5 - log((1 + sin_lat) / (1 - sin_lat)) / (4 * pi)

  connection <- file(path, "wb")
  on.exit(close(connection))
  writeBin(as_uint32(x), connection, size = 4, endian = "little")
  writeBin(as_uint32(y), connection, size = 4, endian = "little")
  writeBin(as.integer(round(trees$diameter * 10)), connection, size = 2, endian = "little")
}

# R integers are signed, so the upper half wraps to negatives with the same bits.
as_uint32 <- function(fraction) {
  value <- floor(fraction * 2^32)
  as.integer(ifelse(value >= 2^31, value - 2^32, value))
}

if (sys.nframe() == 0) do.call(main, as.list(commandArgs(trailingOnly = TRUE)))
