# Constants: colors, sources and the choices offered in the panels.

# Neighborhoods with less of their land (%) zoned residential are grayed out and not ranked.
# The line falls in a gap: every neighborhood has either under 2% or at least 14%.
MIN_RESIDENTIAL_SHARE <- 10
NOT_RESIDENTIAL <- "Mostly business or industry"

CANOPY_YEAR <- 2019 # when the tree canopy was measured
TREE_LIST_DATE <- as.Date("2026-12-10") # when the street tree inventory was downloaded

CRS_FEET <- 2913 # Oregon North, US feet: areas, distances and the printed maps
CRS_LONLAT <- 4326 # the web map

NO_DATA_COLOR <- "#e6e6e2"
UNKNOWN_COLOR <- "#9a9a96"
HIGHLIGHT_COLOR <- "#e6007a"

# ---- Street trees layer -------------------------------------------------------

DIAMETER_CLASSES <- c(
  "Under 3 in" = -Inf, "3 to 6 in" = 3, "6 to 12 in" = 6, "12 to 24 in" = 12, "24 in and over" = 24
)

# `column` is the field in the tree table; NULL draws every tree alike. The four
# hues used for categories stay distinguishable to color-blind readers in any pairing.
TREE_STYLES <- list(
  type = list(
    label = "Functional type", column = "type",
    colors = c(
      "Broadleaf deciduous" = "#00b894", "Broadleaf evergreen" = "#f2a600",
      "Coniferous evergreen" = "#257de0", "Coniferous deciduous" = "#d6336c",
      "Unknown" = UNKNOWN_COLOR
    )
  ),
  condition = list(
    label = "Condition", column = "condition",
    colors = c(
      "Excellent" = "#257de0", "Good" = "#00b894", "Fair" = "#f2a600",
      "Poor" = "#d6336c", "Dead" = "#3a3a3a"
    )
  ),
  size = list(
    label = "Mature size", column = "size",
    colors = c(
      "Small" = "#8cc98a", "Medium" = "#3d9a50", "Large" = "#0b4a24", "Unknown" = UNKNOWN_COLOR
    )
  ),
  diameter = list(
    label = "Trunk diameter", column = "diameter_class",
    colors = stats::setNames(
      c("#a5d6a0", "#6fba74", "#3d9a50", "#1d7338", "#0b4a24"), names(DIAMETER_CLASSES)
    )
  ),
  wires = list(
    label = "Overhead wires", column = "wires",
    colors = c("High voltage" = "#d6336c", "Other wires" = "#f2a600", "None" = "#b4b4ae")
  ),
  single = list(label = "Single symbol", column = NULL, colors = c("Street tree" = "#1d7338"))
)

# ---- Map shading --------------------------------------------------------------

# Metrics with a `hood_field` are published by the city for whole neighborhoods; the rest come
# from the street tree inventory and also work by hexagon. Metrics with a `column` are the
# mean of that column times `scale`, hidden for areas with fewer than `min_trees` trees.
# `density` and `count` are computed in area_values().
METRICS <- list(
  canopy = list(
    label = sprintf("Tree canopy (%% of land, %d)", CANOPY_YEAR), digits = 1, suffix = "%",
    unit_label = " tree canopy", hood_field = "canopy"
  ),
  low_income = list(
    label = "Lower-income households (%)", digits = 0, suffix = "%",
    unit_label = " lower-income households", hood_field = "low_income"
  ),
  density = list(
    label = "Street trees per acre", digits = 1, suffix = "", unit_label = " street trees per acre"
  ),
  count = list(
    label = "Number of street trees", digits = 0, suffix = "", unit_label = " street trees"
  ),
  diameter = list(
    label = "Average trunk diameter (in)", digits = 1, suffix = "",
    column = "diameter", scale = 1, min_trees = 10
  ),
  poor = list(
    label = "Poor or dead (%)", digits = 0, suffix = "%",
    column = "is_poor", scale = 100, min_trees = 10
  ),
  conifer = list(
    label = "Conifers (%)", digits = 0, suffix = "%",
    column = "is_conifer", scale = 100, min_trees = 10
  ),
  wires = list(
    label = "Under high-voltage wires (%)", digits = 0, suffix = "%",
    column = "is_high_voltage", scale = 100, min_trees = 10
  )
)

# Hexagons cut to slivers at the boundary give meaningless densities.
MIN_HEX_ACRES <- 1

RAMPS <- list(
  Greens = c("#dcefd9", "#8cc98a", "#3d9a50", "#0b4a24"),
  Blues = c("#cce3fd", "#6aabf1", "#2370cd", "#0e3d7e"),
  Oranges = c("#fde3cf", "#f7a76c", "#d9621c", "#7d3206")
)

CLASS_MODES <- c(
  "Natural breaks" = "fisher", "Equal count (quantile)" = "quantile", "Equal interval" = "equal"
)

AREA_UNITS <- c("Neighborhoods" = "hood", "Hexagons in one neighborhood" = "hex")

# ---- Panels -------------------------------------------------------------------

OSM_URL <- "https://tile.openstreetmap.org/{z}/{x}/{y}.png"
OSM_CREDIT <- "&copy; OpenStreetMap contributors"
BASEMAPS <- list(
  gray = list(
    label = "OpenStreetMap, gray", url = OSM_URL, credit = OSM_CREDIT, class = "tiles-gray"
  ),
  osm = list(label = "OpenStreetMap", url = OSM_URL, credit = OSM_CREDIT, class = ""),
  satellite = list(
    label = "Satellite (Esri)",
    url = paste0(
      "https://server.arcgisonline.com/ArcGIS/rest/services/",
      "World_Imagery/MapServer/tile/{z}/{y}/{x}"
    ),
    credit = "Esri, Maxar, Earthstar Geographics", class = ""
  ),
  none = list(label = "None")
)

# Space kept clear when the map zooms to an area, so the note at the top (#caption in
# app.css) does not cover it. Pixels: left, top.
MAP_PADDING <- c(0, 100)

# Saved views, in presenting order. Canopy uses equal-count classes because a few very green
# neighborhoods would otherwise push all the sparse ones into a single color. Each module
# applies the part that concerns it.
VIEWS <- list(
  canopy = list(
    label = "1. Tree canopy", extent = "city", tab = "ranking",
    trees = FALSE, shading = TRUE, metric = "canopy", unit = "hood", basis = "need",
    mode = "quantile"
  ),
  street = list(
    label = "2. Street trees", extent = "city", tab = "ranking",
    trees = FALSE, shading = TRUE, metric = "density", unit = "hood", basis = "street",
    mode = "fisher"
  ),
  inside = list(
    label = "3. Inside the neighborhood", extent = "hood", tab = "ranking",
    trees = FALSE, shading = TRUE, metric = "density", unit = "hex", basis = "planted",
    mode = "fisher"
  ),
  trees = list(
    label = "4. Its street trees", extent = "hood", tab = "details",
    trees = TRUE, shading = FALSE, metric = "density", unit = "hex", basis = "planted",
    mode = "fisher"
  )
)

RANKING_BASES <- c(
  "Need for trees" = "need",
  "Tree canopy" = "canopy",
  "Street trees per acre" = "street",
  "Street trees per acre, only land near them" = "planted"
)

# Category fields that can be filtered with checkboxes.
FILTER_FIELDS <- c(
  condition = "Condition", type = "Functional type", size = "Mature size", wires = "Overhead wires"
)
DIAMETER_RANGE <- c(0, 100)

STATISTIC_FIELDS <- c(
  "Species" = "species", "Genus" = "genus", "Functional type" = "type",
  "Condition" = "condition", "Mature size" = "size", "Trunk diameter" = "diameter_class",
  "Overhead wires" = "wires", "Planting site" = "site"
)
# These keep their natural order; other fields are sorted by frequency.
ORDERED_FIELDS <- c("condition", "size", "diameter_class", "wires")

TABLE_COLUMNS <- c(
  "ID" = "id", "Species" = "species", "Latin name" = "latin", "Condition" = "condition",
  "Diameter (in)" = "diameter", "Mature size" = "size", "Type" = "type", "Wires" = "wires",
  "Site" = "site", "Address" = "address", "Surveyed" = "date"
)

# Named vector for a select input: labels as names, keys as values.
choices_from <- function(x) stats::setNames(names(x), vapply(x, `[[`, "", "label"))
