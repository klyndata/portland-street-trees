set_filters <- function(session, ...) {
  do.call(session$setInputs, c(list(area = "hood"), all_criteria(...)))
  session$elapse(300) # past the debounce
}

test_that("filters separate the area choice from the rest", {
  state <- new_state(st_johns)
  testServer(mod_filters_server, args = list(db = db, state = state), {
    set_filters(session)
    result <- session$getReturned()
    expect_equal(sum(result$shown()), 8212)
    expect_equal(sum(result$matches()), 252205)

    session$setInputs(area = "city", condition = "Dead")
    session$elapse(300)
    expect_equal(sum(result$shown()), sum(db$trees$condition == "Dead"))

    state$hood(hood_id("Argay"))
    session$setInputs(area = "hood", condition = levels(db$trees$condition))
    session$elapse(300)
    expect_equal(sum(result$shown()), db$hoods$n_trees[hood_id("Argay")])
  })
})

test_that("a click in the ranking selects, and a double-click also opens the details", {
  state <- new_state(st_johns)
  testServer(mod_ranking_server, args = list(db = db, state = state), {
    session$setInputs(basis = "need", pick = "3")
    expect_equal(state$item(), list(kind = "hood", index = 3L))
    expect_equal(state$hood(), 3L)
    expect_null(state$tab$get())

    session$setInputs(open = "4")
    expect_equal(state$hood(), 4L)
    expect_equal(state$tab$get(), "details")
    expect_null(state$camera$get())
  })
})

test_that("clicking the chosen neighborhood again lets go of it", {
  state <- new_state(st_johns)
  testServer(mod_ranking_server, args = list(db = db, state = state), {
    session$setInputs(basis = "need", pick = "3")
    session$setInputs(pick = 3L)
    expect_null(state$hood())
    expect_null(state$item())
    expect_equal(state$camera$get()$bounds, view_bounds(db, "city"))
    expect_match(output$summary$html, "All Portland")
  })

  testServer(mod_filters_server, args = list(db = db, state = state), {
    set_filters(session)
    expect_equal(sum(session$getReturned()$shown()), nrow(db$trees))
    expect_equal(session$getReturned()$place(), "Portland")
  })
})

test_that("a tree without photos says so and still links to its spot", {
  without <- which(!db$trees$species %in% db$photos$species)[1]
  html <- as.character(tree_details(db, without, "photos"))
  expect_match(html, "No openly licensed photos")
  expect_match(html, "map_action=pano")
  expect_no_match(html, "<img")
})

test_that("a signal fires again when the same value is sent twice", {
  testServer(function(input, output, session) {
    ping <- signal()
    count <- reactiveVal(0)
    observeEvent(ping$get(), count(count() + 1))
  }, {
    ping$send("ranking")
    session$flushReact()
    ping$send("ranking")
    session$flushReact()
    expect_equal(count(), 2)
  })
})

test_that("every saved view refers to things that exist", {
  for (view in VIEWS) {
    expect_true(view$unit %in% AREA_UNITS)
    expect_length(view_bounds(db, view$extent, st_johns), 4)
    expect_true(view$basis %in% names(db$ranking))
  }
})

test_that("the ranking summary covers a neighborhood, the city and unranked places", {
  summary_of <- function(...) as.character(ranking_summary(db, ...))
  expect_match(summary_of("need", hood_id("Argay")), "Highest need of 87")
  expect_match(summary_of("canopy"), "Median of 87")
  expect_match(summary_of("street", hood_id("Downtown")), "not ranked")
})

test_that("the note on the map says which trees are shown", {
  note <- function(...) as.character(map_caption(...))
  expect_match(note(FALSE, "canopy"), "2019: all trees")
  expect_match(note(FALSE, "density"), "Street trees only")
  expect_match(note(TRUE, "canopy"), "Dots: street trees only")
  expect_null(map_caption(FALSE))
})
