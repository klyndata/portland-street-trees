# Driving the app in a real browser, for test-app.R.

# Starts the app and stops it when the calling test ends.
local_app <- function(env = parent.frame()) {
  app <- shinytest2::AppDriver$new(
    app_dir,
    name = "street-trees", width = 1440, height = 860, load_timeout = 60000
  )
  withr::defer(app$stop(), envir = env)
  app$wait_for_js("document.body.dataset.trees === 'ready'", timeout = 30000)
  app$wait_for_idle()
  app
}

expect_no_app_errors <- function(app) {
  expect_equal(app$get_js("document.querySelectorAll('.shiny-output-error').length"), 0)
  logs <- app$get_logs()
  expect_equal(logs$message[logs$level %in% c("error", "throw")], character(0))
}

# ---- Reading the page ----

map_position <- function(app) {
  app$get_js("[TreeMap.map.getZoom(), TreeMap.map.getCenter().lat, TreeMap.map.getCenter().lng]")
}
map_zoom <- function(app) map_position(app)[[1]]
open_tab <- function(app) app$get_js("document.querySelector('#tabs .active').dataset.value")
chosen_hood <- function(app) app$get_js("document.querySelector('#hood').value")
trees_on <- function(app) app$get_js("document.querySelector('#layers-trees').checked")

wait_for_text <- function(app, selector, text) {
  app$wait_for_js(sprintf(
    "(document.querySelector('%s')?.innerText ?? '').includes('%s')", selector, text
  ))
}
wait_for_zoom <- function(app, zoom) {
  app$wait_for_js(sprintf("TreeMap.map.getZoom() === %s", zoom))
}

# ---- Acting on it ----

# A scripted click, which also reaches elements that are scrolled out of view.
click_on <- function(app, selector) {
  app$run_js(sprintf("document.querySelector('%s').click()", selector))
}

show_tab <- function(app, name) {
  click_on(app, sprintf("#tabs [data-value=%s]", name))
  app$wait_for_idle()
}

# As if chosen by hand in the toolbar.
choose_hood <- function(app, hood) {
  app$run_js(sprintf(
    "(() => {
       const picker = document.querySelector('#hood');
       picker.value = '%s';
       picker.dispatchEvent(new Event('change', { bubbles: true }));
     })()", hood
  ))
  app$wait_for_idle()
}

# Real mouse clicks on the nth row of the ranking.
click_rank <- function(app, n, times = 1) {
  at <- app$get_js(sprintf(
    "(() => {
       const box = document.querySelectorAll('.rank')[%d].getBoundingClientRect();
       return [box.x + 60, box.y + box.height / 2];
     })()", n - 1
  ))
  mouse <- app$get_chromote_session()$Input
  for (i in seq_len(times)) {
    for (type in c("mousePressed", "mouseReleased")) {
      mouse$dispatchMouseEvent(
        type = type, x = at[[1]], y = at[[2]], button = "left", clickCount = i
      )
    }
  }
}

# Keeps the next click from counting as the second half of a double-click.
end_double_click <- function() Sys.sleep(.6)

expect_photo_popup <- function(app) {
  app$wait_for_js("[...document.querySelectorAll('.photos img')].some(i => i.naturalWidth > 0)")
  click_on(app, ".modal-footer button")
  app$wait_for_js("!document.querySelector('.modal')")
}
