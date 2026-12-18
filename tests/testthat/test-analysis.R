test_that("match_trees applies every criterion", {
  expect_true(all(match_trees(db$trees, all_criteria())))
  expect_equal(
    sum(match_trees(db$trees, all_criteria(condition = "Poor"))),
    sum(db$trees$condition == "Poor")
  )
  expect_false(any(match_trees(db$trees, all_criteria(size = character(0)))))

  big_maples <- match_trees(
    db$trees, all_criteria(species = "Norway maple", diameter = c(30, 100))
  )
  expect_setequal(as.character(db$trees$species[big_maples]), "Norway maple")
  expect_gte(min(db$trees$diameter[big_maples]), 30)
})

test_that("encode_trees marks hidden and selected trees", {
  trees <- data.frame(condition = c("Excellent", "Poor", "Dead", "Good"))
  codes <- encode_trees(
    trees, "condition",
    visible = c(TRUE, TRUE, FALSE, TRUE), selected = c(FALSE, TRUE, FALSE, FALSE)
  )
  expect_equal(as.integer(codes), c(0, TREE_SELECTED, TREE_HIDDEN, 1))
})

test_that("every style has a color for every tree", {
  for (style in names(TREE_STYLES)) expect_false(anyNA(tree_classes(db$trees, style)))
})

test_that("area_values agrees with a direct calculation", {
  everything <- rep(TRUE, nrow(db$trees))
  expect_equal(area_values(db, "count", "hood", everything)[st_johns], 8212)
  expect_equal(
    area_values(db, "density", "hood", everything)[st_johns], 8212 / db$hoods$acres[st_johns]
  )
  expect_equal(
    area_values(db, "poor", "hood", everything)[st_johns],
    100 * mean(db$trees$condition[(db$trees$hood == st_johns)] %in% c("Poor", "Dead"))
  )
})

test_that("shares of a handful of trees are withheld", {
  few <- seq_len(nrow(db$trees)) %in% which((db$trees$hood == st_johns))[1:9]
  expect_true(all(is.na(area_values(db, "poor", "hood", few))))
})

test_that("classify_values copes with empty, constant and missing values", {
  expect_null(classify_values(c(NA, NA), "density")$legend)

  constant <- classify_values(c(2, 2, NA), "density")
  expect_equal(nrow(constant$legend), 1)
  expect_equal(constant$colors[3], NO_DATA_COLOR)

  for (mode in CLASS_MODES) {
    classes <- classify_values(c(1:50, NA), "density", mode, n_classes = 5)
    expect_equal(nrow(classes$legend), 5)
    expect_setequal(classes$colors[1:50], classes$legend$color)
  }
})

test_that("canopy is shaded for neighborhoods and never for hexagons", {
  everything <- rep(TRUE, nrow(db$trees))
  expect_equal(area_values(db, "canopy", "hood", everything), db$hoods$canopy)
  expect_true(all(is.na(area_values(db, "canopy", "hex", everything))))
})

test_that("neighborhoods that are not residential are neither shaded nor ranked", {
  options <- list(
    unit = "hood", metric = "canopy", mode = "fisher", n_classes = 5, ramp = "Greens"
  )
  layer <- shading_layer(db, options, TRUE, st_johns)
  expect_equal(is.na(layer$values), !db$hoods$is_residential)
  for (ranking in db$ranking) {
    expect_setequal(ranking$table$id, which(db$hoods$is_residential))
  }
})

test_that("hexagon shading covers one neighborhood", {
  options <- list(
    unit = "hex", metric = "count", mode = "fisher", n_classes = 5, ramp = "Greens"
  )
  layer <- shading_layer(db, options, rep(TRUE, nrow(db$trees)), st_johns)
  expect_equal(unique(db$hexes$hood[layer$rows]), st_johns)
  expect_equal(sum(layer$values), 8212)
})

test_that("rank_lowest orders from the lowest, with ties sharing a rank", {
  ranking <- rank_lowest(c("A", "B", "C", "D"), c(10, 2, 2, 1), c(TRUE, TRUE, TRUE, FALSE))
  expect_equal(ranking$table$name, c("B", "C", "A"))
  expect_equal(ranking$table$rank, c(1, 1, 3))
  expect_equal(c(ranking$n, ranking$median), c(3, 2))
  expect_null(standing_of(ranking, 4))
  expect_equal(standing_of(ranking, 1)$rank, 3)
})

test_that("rank_lowest puts tiers before values", {
  ranking <- rank_lowest(c("A", "B", "C"), c(1, 9, 5), tier = c(2, 1, 1))
  expect_equal(ranking$table$name, c("C", "B", "A"))
})

test_that("compare_to_median words the difference", {
  expect_equal(compare_to_median(1, 2), "50% below the median")
  expect_equal(compare_to_median(3, 2), "50% above the median")
  expect_equal(compare_to_median(2.05, 2), "about the median")
})

test_that("find_area prefers a hexagon of the given neighborhood", {
  tree <- db$trees[which(db$trees$hood == st_johns)[1], ]
  expect_equal(
    find_area(db, tree$lng, tree$lat, st_johns), list(kind = "hex", index = tree$hex)
  )
  expect_equal(find_area(db, tree$lng, tree$lat), list(kind = "hood", index = st_johns))
  expect_equal(
    find_area(db, tree$lng, tree$lat, hood_id("Argay")), list(kind = "hood", index = st_johns)
  )
  expect_null(find_area(db, -120, 40))
})

test_that("hexagon shading falls back to neighborhoods when none is chosen", {
  options <- list(unit = "hex", metric = "density", mode = "fisher", n_classes = 5, ramp = "Greens")
  layer <- shading_layer(db, options, rep(TRUE, nrow(db$trees)), hood = NULL)
  expect_equal(layer$unit, "hood")
  expect_length(layer$rows, nrow(db$hoods))
  expect_equal(nrow(layer$legend), 5)
})
