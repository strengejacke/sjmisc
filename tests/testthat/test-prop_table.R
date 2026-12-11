# R-devel keeps the "call" attribute of xtabs() in some ftable objects. The
# calls differ between flat_table() and the expected tables, so we drop them.
drop_call <- function(x) {
  attr(x, "call") <- NULL
  x
}

test_that("flat_table uses fractional weights for percentages", {
  d <- data.frame(
    group = factor(c("a", "a", "b", "b")),
    response = factor(c("x", "y", "x", "y")),
    w = c(0.1, 0.25, 0.3, 0.55)
  )
  counts <- stats::xtabs(w ~ group + response, data = d)
  margins <- list(cell = NULL, row = 1L, col = 2L)

  for (margin in names(margins)) {
    expected <- round(stats::ftable(prop.table(counts, margins[[margin]])) * 100, 9)
    expect_equal(
      drop_call(flat_table(d, group, response, weights = w, margin = margin, digits = 9)),
      drop_call(expected)
    )
  }

  expect_equal(
    drop_call(flat_table(d, group, response, weights = w)),
    drop_call(stats::ftable(round(counts)))
  )
  expect_equal(
    drop_call(flat_table(d, group, response, margin = "col")),
    drop_call(stats::ftable(prop.table(stats::xtabs(~ group + response, data = d), 2L)) * 100)
  )
})

test_that("weighted percentages retain the levels of a single factor", {
  d <- data.frame(
    group = factor(c("a", "a", "b", "b"), levels = c("a", "b", "unused")),
    w = c(0.2, 0.3, 0.7, 0)
  )
  expected <- stats::ftable(d["group"])
  expected[] <- c(41.67, 58.33, 0)

  expect_equal(flat_table(d, group, weights = w, margin = "cell"), expected)
  expect_equal(flat_table(d, group, weights = w, margin = "row"), expected)

  expected[] <- c(100, 100, NaN)
  expect_equal(flat_table(d, group, weights = w, margin = "col"), expected)
})

test_that("flat_table adds totals while retaining the labels of a multiway table", {
  d <- data.frame(
    region = c("North", "North", "South", "South", "South"),
    survey = c(1, 2, 1, 1, 2),
    decision = c("Yes", "No", "No", "Yes", "No")
  )
  d$survey <- sjlabelled::set_labels(d$survey, labels = c(First = 1, Second = 2))
  original <- flat_table(d, region, survey, decision)
  result <- flat_table(d, region, survey, decision, show.totals = TRUE)

  counts <- as.table(result)
  expect_s3_class(result, "ftable")
  expected <- stats::addmargins(as.table(original))
  class(expected) <- "table"
  expect_equal(counts, expected)
  expect_equal(counts["North", "First", "Sum"], 1)
  expect_equal(counts["South", "Sum", "Sum"], 3)
  expect_equal(counts["Sum", "Sum", "Sum"], 5)
  expect_equal(
    flat_table(d, region, survey, decision, show.totals = FALSE),
    original
  )
})

test_that("flat_table totals support a single variable and distinct total labels", {
  d <- data.frame(response = factor(c("Sum", "Sum", "Other")), w = c(2, 1, 5))
  result <- flat_table(d, response, weights = w, show.totals = TRUE)
  counts <- as.table(result)
  expect_identical(as.integer(dim(counts)), 3L)
  expect_equal(as.numeric(counts), c(5, 3, 8))
  expect_identical(dimnames(counts), list(response = c("Other", "Sum", "Sum.1")))

  empty <- data.frame(response = factor(c(NA, NA)))
  result <- flat_table(empty, response, show.totals = TRUE)
  counts <- as.table(result)
  expect_identical(as.integer(dim(counts)), 1L)
  expect_equal(as.numeric(counts), 0)
  expect_identical(dimnames(counts), list(response = "Sum"))
})

test_that("flat_table prints separate weighted totals for each group", {
  d <- data.frame(
    group = c("b", "a", "b", "a", NA),
    treatment = factor(c("A", "A", "B", "B", "A")),
    response = factor(c("No", "Yes", "Yes", "No", "No")),
    w = c(2, 1, 3, 4, 10)
  )
  grouped <- dplyr::group_by(d, group)
  output <- capture.output(
    flat_table(grouped, treatment, response, weights = w, show.totals = TRUE)
  )
  for (group in c("a", "b")) {
    rows <- !is.na(d$group) & d$group == group
    expected <- drop_call(flat_table(d[rows, ], treatment, response, weights = w,
                                     show.totals = TRUE))
    expect_true(all(capture.output(print(expected)) %in% output))
  }

  expect_error(
    flat_table(d, treatment, response, margin = "row", show.totals = TRUE),
    'margin = "counts"',
    fixed = TRUE
  )
})
