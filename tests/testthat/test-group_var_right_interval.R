test_that("right.interval = FALSE groups start at the lower bound", {
  x <- c(50, 52, 57, 63, 80)
  expect_equal(group_var(x, size = 5), c(1, 1, 2, 3, 4))
  expect_equal(group_labels(x, size = 5), c("50-54", "55-59", "60-64", "80-84"))
})

test_that("right.interval = TRUE groups end at the upper bound", {
  x <- c(50, 52, 57, 63, 80)
  expect_equal(group_var(x, size = 5, right.interval = TRUE), c(1, 2, 3, 4, 5))
  expect_equal(
    group_labels(x, size = 5, right.interval = TRUE),
    c("46-50", "51-55", "56-60", "61-65", "76-80")
  )
})
