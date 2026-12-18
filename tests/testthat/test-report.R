test_that("the report exports for every tree style and shading metric", {
  file <- withr::local_tempfile(fileext = ".pdf")
  shading <- list(
    unit = "hood", metric = "density", mode = "fisher", n_classes = 5, ramp = "Greens"
  )

  for (style in names(TREE_STYLES)) {
    write_report_pdf(file, db, list(
      hood = st_johns, title = "Test", shading = shading, tree_style = style
    ))
    expect_gt(file.size(file), 100000)
  }
  png <- withr::local_tempfile(fileext = ".png")
  for (metric in names(METRICS)) {
    shading$metric <- metric
    write_report_png(png, 2, db, list(
      hood = st_johns, title = "Test", shading = shading, tree_style = "type"
    ))
    expect_gt(file.size(png), 50000)
  }
})

test_that("the report draws for any neighborhood", {
  shading <- list(
    unit = "hood", metric = "canopy", mode = "fisher", n_classes = 5, ramp = "Greens"
  )
  file <- withr::local_tempfile(fileext = ".pdf")
  # The airport is not ranked; Crestwood has the fewest street trees.
  for (name in c("Argay", "Portland Airport (PDX)", "Crestwood")) {
    options <- list(hood = hood_id(name), title = "Test", shading = shading, tree_style = "type")
    expect_no_warning(write_report_pdf(file, db, options))
  }
})
