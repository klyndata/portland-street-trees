test_that("the data covers the whole inventory", {
  expect_equal(nrow(db$trees), 252205)
  expect_equal(db$hoods$n_trees[st_johns], 8212)
  expect_equal(nrow(db$hoods), 95)
  expect_false(anyNA(sf::st_drop_geometry(db$hoods)))
})

test_that("neighborhood areas are in acres", {
  # St. Johns has about 8.5 square miles of land.
  expect_equal(db$hoods$acres[st_johns] / 640, 8.5, tolerance = .01)
  # The city's acreage matches every shape, so lakes are holes in both.
  measured <- as.numeric(sf::st_area(db$hoods)) / 43560
  expect_lt(max(abs(measured / db$hoods$acres - 1)), .01)
})

test_that("outlines have no holes and keep to the neighborhood", {
  expect_length(db$outlines, nrow(db$hoods))
  n_rings <- unlist(lapply(sf::st_cast(db$outlines, "MULTIPOLYGON"), lengths))
  expect_true(all(n_rings == 1))
  grown <- as.numeric(sf::st_area(db$outlines)) / as.numeric(sf::st_area(db$hoods))
  expect_gt(min(grown), .99)
})

test_that("every tree is in a hexagon of its own neighborhood", {
  expect_equal(db$hexes$hood[db$trees$hex], db$trees$hood)
})

test_that("the browser file has one ten-byte record per tree", {
  expect_equal(file.size(file.path(app_dir, "www/trees.bin")), 10 * nrow(db$trees))
})

test_that("the canopy figures are the 2019 ones", {
  # The city's layer also holds 2014, under the name canopy_cover: 18.5% for St. Johns.
  expect_equal(db$hoods$canopy[st_johns], 19.14, tolerance = .001)
  expect_equal(db$hoods$canopy_2014[st_johns], 18.5)
})

test_that("no neighborhood is close to the residential cutoff", {
  share <- db$hoods$residential_share
  expect_lt(max(share[!db$hoods$is_residential]), 2)
  expect_gt(min(share[db$hoods$is_residential]), 14)
  expect_false(any(db$hoods$is_residential[hood_id(c("Downtown", "Lloyd District"))]))
})

test_that("the app opens on the residential neighborhood most in need", {
  expect_equal(db$hoods$name[db$most_in_need], "Argay")
  expect_equal(db$hoods$priority[db$most_in_need], 1)
  # No top-priority residential neighborhood has less canopy.
  rivals <- db$hoods$priority == 1 & db$hoods$is_residential
  expect_equal(db$hoods$canopy[db$most_in_need], min(db$hoods$canopy[rivals]))
})

test_that("nearly every listed kind of tree has credited photos", {
  top_kinds <- unique(unlist(lapply(
    split(db$trees$species, db$trees$hood),
    function(x) names(utils::head(sort(table(x), decreasing = TRUE), 5))
  )))
  expect_gt(mean(setdiff(top_kinds, "Unknown") %in% db$photos$species), .95)
  expect_true(all(nzchar(db$photos$credit)))
  expect_true(all(db$photos$license %in% names(PHOTO_LICENSES)))
})
