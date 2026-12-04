context("sjmisc, row_means")

library(sjmisc)

dat <- data.frame(
  c1 = c(1,2,NA,4),
  c2 = c(NA,2,NA,5),
  c3 = c(NA,4,NA,NA),
  c4 = c(2,3,7,8),
  c5 = c(1,7,5,3)
)

test_that("std, row_means", {
  tmp <- row_means(dat, n = 4, append = FALSE)
  expect_equal(sum(is.na(tmp[[1]])), 2)

  tmp <- row_means(dat, n = .4, append = FALSE)
  expect_equal(sum(is.na(tmp[[1]])), 0)

  # this one is R-behaviour, because round(2.5) = 2
  tmp <- row_means(dat, n = .5, append = FALSE)
  expect_equal(sum(is.na(tmp[[1]])), 0)

  tmp <- row_means(dat, n = .51, append = FALSE)
  expect_equal(sum(is.na(tmp[[1]])), 1)

  expect_message(row_means(dat[, 1, drop = FALSE], n = 0))
})

test_that("row_means can require at least a selected proportion", {
  x <- data.frame(q1 = c(1, 2), q2 = c(2, NA), q3 = c(1, 1), other = 100)

  rounded <- row_means(x, q1:q3, n = .75, append = FALSE)
  strict <- row_means(x, q1:q3, n = .75, n.round = "ceiling", append = FALSE)
  floored <- row_means(x, q1:q3, n = .9, n.round = "floor", append = FALSE)

  expect_equal(rounded$rowmeans, c(4/3, 1.5))
  expect_equal(strict$rowmeans, c(4/3, NA))
  expect_equal(floored$rowmeans, c(4/3, 1.5))
})

test_that("strict proportional thresholds accept exact fractions", {
  x <- as.data.frame(rbind(c(rep(1, 14), rep(NA, 86)),
                          c(rep(1, 13), rep(NA, 87))))

  expect_equal(row_means(x, n = .14, n.round = "ceiling",
                         append = FALSE)$rowmeans, c(1, NA))
})
