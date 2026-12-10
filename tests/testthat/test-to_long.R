context("sjmisc, to_long")

library(sjmisc)

test_that("to_long, data with id column", {
  d <- data.frame(id = 1:2, a1 = c(1, 2), a2 = c(3, 4), b1 = c(5, 6), b2 = c(7, 8))
  out <- to_long(d, keys = "k", values = c("a", "b"), c("a1", "a2"), c("b1", "b2"))
  expect_equal(colnames(out), c("id", "k", "a", "b"))
  expect_equal(out$a, c(1, 2, 3, 4))
  expect_equal(out$b, c(5, 6, 7, 8))
  expect_equal(out$id, c(1L, 2L, 1L, 2L))
})

test_that("to_long, data without id column", {
  d <- data.frame(g = c("x", "y"), a1 = c(1, 2), a2 = c(3, 4), b1 = c(5, 6), b2 = c(7, 8))
  out <- to_long(d, keys = "k", values = c("a", "b"), c("a1", "a2"), c("b1", "b2"))
  expect_equal(colnames(out), c("g", "k", "a", "b"))
  expect_equal(out$a, c(1, 2, 3, 4))
  expect_equal(out$b, c(5, 6, 7, 8))
})

test_that("to_long, single group of columns", {
  d <- data.frame(g = c("x", "y"), a1 = c(1, 2), a2 = c(3, 4), z = c(9, 9))
  out <- to_long(d, keys = "k", values = "a", c("a1", "a2"))
  expect_equal(colnames(out), c("g", "z", "k", "a"))
  expect_equal(out$a, c(1, 2, 3, 4))
  expect_equal(out$k, c("a1", "a1", "a2", "a2"))
})
