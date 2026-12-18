# Where Portland Needs Trees Most

A QGIS-style R Shiny map and printable report on the Portland neighborhoods shortest on trees. It opens on the residential neighborhood most in need, and describes any other you pick.

It shows two different things: tree canopy (the share of land shaded by any tree) and street trees (trees planted along roads, counted one by one).

```sh
Rscript -e 'shiny::runApp(launch.browser = TRUE)'   # run
Rscript -e 'shinytest2::test_app()'                 # test (needs Chrome)
Rscript data-raw/prep.R ~/Downloads                 # rebuild the data
Rscript data-raw/photos.R                           # refresh the photo list
```

## Layout

| Path | What it holds |
|---|---|
| `app.R` | Loads the data and starts the app |
| `R/app_ui.R`, `R/app_server.R` | Page skeleton, and the wiring between modules |
| `R/mod_*.R` | One Shiny module per panel |
| `R/state.R` | State the modules share, and the only functions that choose or let go of a place |
| `R/analysis.R`, `R/data.R`, `R/format.R` | Pure functions, no reactivity |
| `R/ui_components.R`, `R/tree_photos.R` | HTML building blocks |
| `R/report_*.R` | The four-page print layout |
| `R/config.R` | Colors, metrics, saved views and other constants |
| `www/js/tree-map.js` | Canvas layer that draws the 252,205 trees |
| `www/js/shell.js` | Menus, panels, double-clicks and the photo strip |
| `data-raw/photos.R` | Openly licensed iNaturalist photos to `data/photos.rds` |
| `data-raw/prep.R` | City downloads to `data/` and `www/trees.bin` |

## Data and method

- **Tree canopy, 2019:** [City of Portland canopy by neighborhood](https://services.arcgis.com/quVN97tn06YNGj9s/arcgis/rest/services/CAN_PRIORITY_NHOOD/FeatureServer/71), from Metro's canopy data. In that layer `PERCENTAGE` is 2019 and `canopy_cover` is 2014. `prep.R` downloads it, and the priority and zoning layers.
- **Need:** the city's [priority tiers](https://www.portland.gov/trees/priority-service-areas) (September 2025, from canopy and household income), then least canopy within a tier. The order within a tier is this app's.
- **Residential:** neighborhoods with under 10% of their land zoned residential are gray and not ranked. The line falls in a gap: all have under 2% or at least 14%.
- 2019 is the latest canopy published by neighborhood. The city's 2025 study gives one citywide figure, 32.4%.
- **Street trees:** City of Portland Street Tree Inventory, active records downloaded December 10, 2026 (`TREE_LIST_DATE` in `R/config.R`; update it when the data is rebuilt). The trees were surveyed from 2022 to 2024.
- Neighborhood shapes come from the canopy layer and leave out water. Street trees per acre divides by all of that land, including industry and parks.
- "Only land near them" counts only the 500-foot hexagons holding at least one street tree.

## Packages

shiny, bslib, leaflet, sf, DT, classInt, bsicons, ragg, jsonlite, htmlwidgets. Tests: testthat, shinytest2, withr.
