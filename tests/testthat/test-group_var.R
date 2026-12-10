context("sjmisc, group_var")

library(sjmisc)

test_that("group_var, negative values", {
  x <- c(-7, -5, -1, 0, 3, 8)
  expect_equal(group_var(x, size = 5), c(1, 2, 2, 3, 3, 4))
  expect_false(anyNA(group_var(x, size = 5)))
  expect_equal(group_labels(x, size = 5), c("-10--6", "-5--1", "0-4", "5-9"))
  expect_equal(group_var(c(0, 3, 8), size = 5), c(1, 1, 2))
})
