test_that("ordinal handles the teens", {
  expect_equal(
    vapply(c(1, 2, 3, 4, 11, 12, 13, 21, 70, 92, 111), ordinal, ""),
    c("1st", "2nd", "3rd", "4th", "11th", "12th", "13th", "21st", "70th", "92nd", "111th")
  )
})

test_that("small values never read as zero", {
  expect_equal(fmt_small(c(0, .007, .06, 1.16), 1), c("0.0", "under 0.1", "0.1", "1.2"))
  expect_equal(fmt_small(.007, 1, prefix = "<"), "<0.1")
  expect_equal(fmt_metric(c(NA, .2, 40), "poor"), c("not enough to show", "under 1%", "40%"))
})

test_that("place names keep their capital mid-sentence", {
  expect_equal(to_mid_sentence("Norway maple"), "Norway maple")
  expect_equal(to_mid_sentence("Street trees per acre"), "street trees per acre")
})
