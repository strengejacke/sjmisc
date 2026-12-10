test_that("descr can exclude selected statistics", {
  dat <- data.frame(group = rep(c("A", "B"), each = 3), value = 1:6, wt = c(1, 2, 3, 3, 2, 1))
  all_columns <- names(descr(dat, value))
  expected <- setdiff(all_columns, c("type", "label"))

  result <- descr(dat, value, show = -c("type", "label"))
  expect_identical(result, descr(dat, value, show = setdiff(expected, "var")))
  expect_identical(names(descr(dat, value, show = "short")), c("var", "n", "NA.prc", "mean", "sd"))

  only_var <- descr(dat, value, show = -all_columns)
  expect_s3_class(only_var, "data.frame")
  expect_identical(names(only_var), "var")

  grouped <- dplyr::group_by(dat, group)
  grouped_expected <- setdiff(names(descr(grouped, value, weights = wt)[[1]]), c("type", "label"))
  excluded <- c("type", "label")
  weighted <- descr(grouped, value, weights = wt, show = -excluded)
  expect_identical(lapply(weighted, names), rep(list(grouped_expected), 2))
})

test_that("grouped weighted descriptions use available statistics", {
  dat <- data.frame(
    group = rep(c("A", "B"), each = 4),
    value = c(1:4, 11:14),
    wt = c(1, 2, 1, 3, 2, 4, 1, 1)
  )
  grouped <- dplyr::group_by(dat, group)
  result <- descr(grouped, weights = wt)

  expect_s3_class(result, "sjmisc_grpdescr")
  expect_equal(length(result), 2L)
  expect_identical(names(result[[1]])[1:3], c("var", "type", "label"))
  expect_identical(names(result[[1]]), names(descr(dat, weights = wt)))
  expected <- vapply(split(dat, dat$group), function(x) {
    stats::weighted.mean(x$value, x$wt)
  }, numeric(1))
  expect_equal(vapply(result, function(x) x$mean, numeric(1)), unname(expected))

  selected <- descr(grouped, weights = wt, show = c("mean", "md", "n", "mean"))
  expect_identical(
    lapply(selected, names),
    rep(list(c("var", "mean", "n", "mean.1")), 2)
  )
  expect_equal(vapply(selected, function(x) x$mean, numeric(1)), unname(expected))

  omitted <- descr(grouped, weights = wt, show = "md")
  expect_identical(lapply(omitted, names), list("var", "var"))
})

test_that("descr works for data without rows", {
  dat <- data.frame(a = c(1, 2, NA), b = c(3, 4, 5), wt = c(1, 2, 3))
  full <- descr(dat[, c("a", "b")])
  empty <- descr(dat[0, c("a", "b")])
  expect_identical(names(empty), names(full))
  expect_identical(empty$var, c("a", "b"))
  expect_identical(empty$n, c(0L, 0L))
  expect_true(all(is.na(empty$mean)))

  full_w <- descr(dat, a, b, weights = wt)
  empty_w <- descr(dat[0, ], a, b, weights = wt)
  expect_identical(names(empty_w), names(full_w))
  expect_identical(empty_w$n, c(0L, 0L))
})
