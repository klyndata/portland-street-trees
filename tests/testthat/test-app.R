# End to end, in a real browser. See helper-app.R.

skip_on_cran()

test_that("the app opens on the neighborhood most in need", {
  app <- local_app()
  expect_match(app$get_text("#menubar h1"), "Where Portland Needs Trees Most")
  expect_match(app$get_text(".data-dates"), "2019\\s+tree canopy")
  expect_match(app$get_text(".data-dates"), "2022 to 2024\\s+street tree survey")
  expect_match(app$get_text("#caption"), "Tree canopy in 2019")
  expect_match(app$get_text(".rank.focus"), "Argay")
  expect_match(app$get_text(".headline"), "Highest need of")
  expect_false(trees_on(app))
  expect_no_app_errors(app)
})

test_that("choosing a neighborhood in the toolbar changes the panels, not the city view", {
  app <- local_app()
  city <- map_position(app)
  choose_hood(app, st_johns)
  wait_for_text(app, "#status-count", "8,212")
  wait_for_text(app, ".headline h3", "St. Johns")
  expect_equal(map_position(app), city)

  # The note at the top of the map leaves St. Johns in full view, in both area views.
  top_left <- view_bounds(db, "hood", st_johns)[c(4, 1)]
  clear_of_note <- sprintf(
    "(() => {
       const note = document.querySelector('#caption');
       const top = TreeMap.map.latLngToContainerPoint([%f, %f]).y;
       return top > note.offsetTop + note.offsetHeight;
     })()", top_left[1], top_left[2]
  )
  expect_true(app$get_js(clear_of_note))
  app$click(selector = "#toolbar [data-value='inside']")
  app$wait_for_js("TreeMap.map.getZoom() >= 12")
  app$wait_for_idle(1000)
  expect_true(app$get_js(clear_of_note))
  expect_match(app$get_text("#caption"), "Street trees only")

  # Letting go there shades the neighborhoods, since there are no hexagons to show.
  city_zoom <- city[[1]]
  choose_hood(app, "")
  wait_for_zoom(app, city_zoom)
  wait_for_text(app, "#layers-shading_legend", NOT_RESIDENTIAL)
  expect_no_app_errors(app)
})

test_that("a ranking row is picked by a click, let go by another and opened by two", {
  app <- local_app()
  city <- map_position(app)
  ids <- as.character(db$ranking$need$table$id)

  click_rank(app, 2)
  app$wait_for_js(sprintf("document.querySelector('.rank.focus').dataset.value === '%s'", ids[2]))
  expect_equal(open_tab(app), "ranking")
  expect_equal(map_position(app), city)
  expect_false(trees_on(app)) # only the user and the saved views switch layers

  app$set_inputs(`layers-trees` = TRUE)
  end_double_click()
  click_rank(app, 2)
  app$wait_for_js("!document.querySelector('.rank.focus')")
  app$wait_for_js("document.querySelector('#hood').value === ''")
  expect_true(trees_on(app))

  end_double_click()
  click_rank(app, 3, times = 2)
  wait_for_text(app, "#identify-details h3", db$hoods$name[as.integer(ids[3])])
  app$wait_for_js("document.querySelector('#tabs .active').dataset.value === 'details'")
  expect_equal(map_zoom(app), city[[1]])
  expect_no_app_errors(app)
})

test_that("quick keyboard clicks on different buttons are not a double-click", {
  app <- local_app()
  app$run_js(
    "document.querySelectorAll('.rank')[6].click();
     document.querySelector('#toolbar [data-value=trees]').click();"
  )
  app$wait_for_js("document.querySelector('.leaflet-trees-pane canvas')")
  expect_true(trees_on(app))
  expect_no_app_errors(app)
})

test_that("while zoomed in, two clicks on the chosen row stay put and one zooms out", {
  app <- local_app()
  city_zoom <- map_zoom(app)
  chosen <- chosen_hood(app)
  app$run_js("TreeMap.map.setZoom(15, { animate: false })")

  click_rank(app, 1, times = 2)
  app$wait_for_js("document.querySelector('#tabs .active').dataset.value === 'details'")
  app$wait_for_idle()
  expect_equal(chosen_hood(app), chosen)
  expect_equal(map_zoom(app), 15)

  show_tab(app, "ranking")
  end_double_click()
  click_rank(app, 1)
  app$wait_for_js("document.querySelector('#hood').value === ''")
  wait_for_zoom(app, city_zoom)
  expect_no_app_errors(app)
})

test_that("clicking a tree shows its record and photos", {
  app <- local_app()
  choose_hood(app, st_johns)
  app$click(selector = "#toolbar [data-value='trees']")
  app$wait_for_js("document.querySelector('.leaflet-trees-pane canvas')")
  app$wait_for_idle()
  expect_true(trees_on(app))

  index <- which(db$trees$hood == st_johns & db$trees$address == "8231 N FESSENDEN ST")[1]
  tree <- db$trees[index, ]
  app$run_js(sprintf("TreeMap.map.setView([%f, %f], 19, {animate: false})", tree$lat, tree$lng))
  app$run_js(sprintf(
    "TreeMap.map.fire('click', {latlng: L.latLng(%.7f, %.7f)})", tree$lat, tree$lng
  ))
  wait_for_text(app, "#identify-details", tree$id)
  expect_match(app$get_text("#identify-details"), tree$address, fixed = TRUE)

  # Photos of the species scroll sideways, and open larger.
  app$wait_for_js("document.querySelector('.tree-photo img').naturalWidth > 0")
  click_on(app, ".photo-arrow[data-target=\"1\"]")
  wait_for_text(app, ".photo-count", "2 of")
  click_on(app, ".photo-arrow[data-target=\"-1\"]")
  wait_for_text(app, ".photo-count", "1 of")
  app$wait_for_js("document.querySelector('.photo-arrow[data-target=\"-1\"]').disabled")
  click_on(app, ".tree-photo .link")
  expect_photo_popup(app)

  # Species in the statistics open photos too; other fields are plain text.
  click_on(app, "#statistics-summary .link")
  expect_photo_popup(app)
  app$set_inputs(`statistics-field` = "genus")
  app$wait_for_js("!document.querySelector('#statistics-summary .link')")
  expect_no_app_errors(app)
})

test_that("a drag box selects trees and filters narrow them", {
  app <- local_app()
  choose_hood(app, st_johns)
  app$set_inputs(
    `map-box` = list(west = -122.75, east = -122.745, south = 45.595, north = 45.6),
    allow_no_input_binding_ = TRUE, priority_ = "event"
  )
  wait_for_text(app, "#status-count", "selected")
  app$click(selector = "#toolbar [data-input='clear']")
  wait_for_text(app, "#status-count", "in the filter")

  app$set_inputs(`filters-area` = "city", `filters-condition` = "Poor")
  wait_for_text(app, "#status-count", "23,014")
  app$click("filters-reset")
  wait_for_text(app, "#status-count", "252,205")
  expect_no_app_errors(app)
})

test_that("the attribute table and the report open", {
  app <- local_app()
  app$click(selector = "#toolbar [data-target='bottom']")
  app$wait_for_js("document.querySelector('#table-table tbody td:nth-child(2)')")
  app$click(selector = "#toolbar [data-action='layout']")
  app$wait_for_js("document.querySelector('#report-preview img')")
  expect_gt(file.size(app$get_download("report-pdf")), 100000)
  expect_no_app_errors(app)
})

test_that("phones get a note that can be closed, and computers do not", {
  app <- local_app()
  note_visible <- "document.querySelector('#phone-note')?.offsetHeight > 0"
  expect_false(app$get_js(note_visible))
  app$set_window_size(390, 760)
  app$wait_for_js(note_visible)
  expect_match(app$get_text("#phone-note"), "works best on a computer")
  click_on(app, "#phone-note button")
  app$wait_for_js("!document.querySelector('#phone-note')")
  expect_no_app_errors(app)
})
