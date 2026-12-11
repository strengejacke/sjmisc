context("sjmisc, frq")

library(sjmisc)
library(dplyr)

data(efc)

test_that("frq", {
  expect_is(frq(efc$e42dep), class = "list")
})

test_that("frq", {
  expect_is(frq(efc$e42dep, sort.frq = "asc"), class = "list")
})

test_that("frq", {
  expect_is(frq(efc, e42dep, e16sex), class = "list")
})

test_that("frq", {
  expect_is(frq(efc, e42dep, e16sex, sort.frq = "asc"), class = "list")
})

test_that("frq", {
  expect_is(frq(efc$c12hour, auto.grp = 5), class = "list")
})

test_that("frq", {
  expect_is(frq(efc, c12hour, e17age, auto.grp = 5), class = "list")
})

test_that("frq", {
  expect_is(frq(efc, c12hour, e17age, auto.grp = 5, sort.frq = "desc"), class = "list")
})

test_that("frq", {
  frq(efc$e42dep, title = "test")

  efc %>%
    dplyr::group_by(c172code) %>%
    frq(e16sex, title = c("1", "2", "3"))
})

test_that("frq preserves grouping when selecting multiple columns and expressions", {
  dat <- data.frame(
    group = c("b", "a", "b", "b", "a", "b", "b", "a", "b"),
    subgroup = rep(c("x", "x", "y"), 3),
    one = c(30, 1, 100, 30, 10, 101, 60, 11, 101),
    two = c(2, 1, 4, 2, 1, 4, 3, 2, 5)
  )
  dat <- dplyr::group_by(dat, group, subgroup)

  tables <- frq(dat, one > mean(one), two, show.na = FALSE)

  expect_equal(lapply(tables, attr, "group"), as.list(rep(c("a, x", "b, x", "b, y"), 2)))
  expect_equal(lapply(tables, attr, "label"), as.list(rep(c("one > mean(one)", "two"), each = 3)))
  expect_equal(
    lapply(tables, function(table) as.character(table$val)),
    c(rep(list(c("FALSE", "TRUE")), 3), list(c("1", "2"), c("2", "3"), c("4", "5")))
  )
  expect_equal(lapply(tables, `[[`, "frq"), list(1:2, 2:1, 1:2, 2:1, 2:1, 2:1))
})

test_that("frq", {
  efc$weights <- abs(rnorm(n = nrow(efc), mean = 1, sd = .5))
  frq(efc, c160age, auto.grp = 5, weights = weights)
  frq(efc, e42dep, weights = weights)
  frq(efc, e42dep, weights = "weights")
  frq(efc, e42dep, weights = efc$weights)

  test.weight <- function(x, y, w) {
    frq(x, y, weights = w)
  }
  test.weight(efc, "neg_c_7", "weights")
})


test_that("unit weights count missing values in the frequency table", {
  x <- data.frame(value = c(1, 2, NA), weight = 1)
  unweighted <- frq(x, value)[[1]]
  weighted <- frq(x, value, weights = weight)[[1]]
  columns <- c("val", "frq", "raw.prc", "valid.prc", "cum.prc")

  expect_equal(as.list(weighted[columns]), as.list(unweighted[columns]))
})

test_that("weighted tables keep missing values that have a known weight", {
  x <- data.frame(value = c(1, 2, NA, 5, NA, NA),
                  weight = c(1, 2, 3, NA, NA, 2))
  weighted <- frq(x, value, weights = weight, show.na = "auto")[[1]]

  expect_equal(weighted$val, c(1, 2, NA))
  expect_equal(weighted$frq, c(1, 2, 5))
  expect_equal(weighted$raw.prc, c(12.5, 25, 62.5))
  expect_equal(weighted$valid.prc, c(33.33, 66.67, NA))
  expect_equal(attr(weighted, "mean"), 5/3)

  x$value <- sjlabelled::set_labels(x$value, labels = c(One = 1, Two = 2))
  labelled <- frq(x, value, weights = weight)[[1]]
  expect_equal(labelled$frq, c(1, 2, 5))
  expect_equal(labelled$label, c("One", "Two", NA))
})

v1 <- c(1, 2, 1, 2, 1, 1)
v2 <- c(1, 2, 1, NA, 1, 1)


test_that("frq can retain numeric-looking character values", {
  x <- c("00", "00", "01", "11", NA_character_)
  default <- frq(x)[[1]]
  retained <- frq(x, coerce.numeric = FALSE)[[1]]

  expect_equal(default$val, c(0, 1, 11, NA))
  expect_identical(retained$val, c("00", "01", "11", NA_character_))
  expect_equal(retained$frq, c(2, 1, 1, 1))
  expect_equal(retained$valid.prc, c(50, 25, 25, NA))
  expect_equal(attr(retained, "mean"), attr(default, "mean"))
})

test_that("frq joins labels using the original character values", {
  skip_if_not_installed("haven")
  x <- haven::labelled(c("01", "01", "1"), c(Padded = "01", Plain = "1", Unused = "02"))
  retained <- frq(x, coerce.numeric = FALSE, show.na = FALSE)[[1]]

  expect_identical(retained$val, c("01", "1", "02"))
  expect_identical(retained$label, c("Padded", "Plain", "Unused"))
  expect_equal(retained$frq, c(2, 1, 0))
})

test_that("frq forwards character value handling to grouped tables", {
  x <- data.frame(group = c("a", "a", "b", "b"), code = c("02", "02", "11", "11"))
  x <- dplyr::group_by(x, group)
  retained <- frq(x, code, coerce.numeric = FALSE, show.na = FALSE)

  expect_identical(lapply(retained, function(table) table$val), list("02", "11"))
  expect_equal(lapply(retained, function(table) table$frq), list(2, 2))
})

test_that("frq, show.na", {
  expect_equal(nrow(frq(v1, show.na = TRUE)[[1]]), 3)
  expect_equal(nrow(frq(v1, show.na = FALSE)[[1]]), 2)
  expect_equal(nrow(frq(v1, show.na = "auto")[[1]]), 2)

  expect_equal(nrow(frq(v2, show.na = TRUE)[[1]]), 3)
  expect_equal(nrow(frq(v2, show.na = FALSE)[[1]]), 2)
  expect_equal(nrow(frq(v2, show.na = "auto")[[1]]), 3)
})


test_that("frq", {
  data(efc)
  efc$e15relat <- to_label(efc$e15relat)
  levels(efc$e15relat) <- c("Hello", "Helo", "Hole", "Apple", "Ape", "System", "Systemic", "new")
  efc$e15relat <- to_character(efc$e15relat)

  frq(efc$e15relat)
  frq(efc, e15relat)
  frq(efc$e15relat, grp.strings = 2)
  frq(efc, e15relat, grp.strings = 2)
  x <- efc$e15relat
  frq(x)
  frq(x, grp.strings = 2)

  efc %>% dplyr::group_by(c172code) %>% frq(c161sex, e15relat, grp.strings = 2)
})

#' # with grouped data frames for which some groups are completely missing,
#' # and also choosing minimum frequencies
#' efc %>%
#'   slice(1:4) %>%
#'   group_by(c12hour) %>%
#'   frq(nur_pst)
#'
#' efc %>%
#'   slice(1:4) %>%
#'   group_by(c12hour) %>%
#'   frq(nur_pst, min.frq = 1)
#'



test_that("frq, string", {
  dat <- data.frame(
    x = c("", "", "a", "a", "b"),
    stringsAsFactors = FALSE
  )

  expect_equal(
    frq(dat$x),
    structure(list(structure(list(
      val = structure(c(1L, 2L, 3L, NA), .Label = c("", "a", "b"), class = "factor"),
      label = c("<none>", "<none>", "<none>", NA),
      frq = c(2L, 2L, 1L, 0L),
      raw.prc = c(40, 40, 20, 0),
      valid.prc = c(40, 40, 20, NA),
      cum.prc = c(40, 80, 100, NA)
    ),
    row.names = c(NA, -4L),
    class = "data.frame",
    label = "x",
    vartype = "character",
    mean = 1.8,
    sd = 0.836660026534076,
    ci = structure(
      list(
        lower = c(-0.147032972460588, -0.147032972460588, -0.753045081153163, 0),
        upper = c(4.14703297246059, 4.14703297246059, 2.75304508115316, 0)
      ),
      class = "data.frame",
      row.names = c(NA, -4L)
    ),
    relative.ci = structure(
      list(
      lower = c(-0.0294065944921176, -0.0294065944921176, -0.150609016230633, 0),
      upper = c(0.829406594492118, 0.829406594492118, 0.550609016230633, 0)
    ),
    class = "data.frame",
    row.names = c(NA, -4L)))),
    class = c("sjmisc_frq", "list"),
    print = "txt",
    encoding = "UTF-8"
    ),
    tolerance = 1e-4
  )

  expect_equal(
    frq(dat[["x"]]),
    structure(list(structure(list(
      val = structure(c(1L, 2L, 3L, NA), .Label = c("", "a", "b"), class = "factor"),
      label = c("<none>", "<none>", "<none>", NA),
      frq = c(2L, 2L, 1L, 0L),
      raw.prc = c(40, 40, 20, 0),
      valid.prc = c(40, 40, 20, NA),
      cum.prc = c(40, 80, 100, NA)
    ),
    row.names = c(NA, -4L),
    class = "data.frame",
    label = "x",
    vartype = "character",
    mean = 1.8,
    sd = 0.836660026534076,
    ci = structure(
      list(
        lower = c(-0.147032972460588, -0.147032972460588, -0.753045081153163, 0),
        upper = c(4.14703297246059, 4.14703297246059, 2.75304508115316, 0)
      ),
      class = "data.frame",
      row.names = c(NA, -4L)
    ),
    relative.ci = structure(
      list(
        lower = c(-0.0294065944921176, -0.0294065944921176, -0.150609016230633, 0),
        upper = c(0.829406594492118, 0.829406594492118, 0.550609016230633, 0)
      ),
      class = "data.frame",
      row.names = c(NA, -4L)))),
    class = c("sjmisc_frq", "list"),
    print = "txt",
    encoding = "UTF-8"
    ),
    tolerance = 1e-4
  )

  expect_equal(
    frq(dat["x"]),
    structure(list(structure(list(
      val = structure(c(1L, 2L, 3L, NA), .Label = c("", "a", "b"), class = "factor"),
      label = c("<none>", "<none>", "<none>", NA),
      frq = c(2L, 2L, 1L, 0L),
      raw.prc = c(40, 40, 20, 0),
      valid.prc = c(40, 40, 20, NA),
      cum.prc = c(40, 80, 100, NA)
    ),
    row.names = c(NA, -4L),
    class = "data.frame",
    label = "x",
    vartype = "character",
    mean = 1.8,
    sd = 0.836660026534076,
    ci = structure(
      list(
        lower = c(-0.147032972460588, -0.147032972460588, -0.753045081153163, 0),
        upper = c(4.14703297246059, 4.14703297246059, 2.75304508115316, 0)
      ),
      class = "data.frame",
      row.names = c(NA, -4L)
    ),
    relative.ci = structure(
      list(
        lower = c(-0.0294065944921176, -0.0294065944921176, -0.150609016230633, 0),
        upper = c(0.829406594492118, 0.829406594492118, 0.550609016230633, 0)
      ),
      class = "data.frame",
      row.names = c(NA, -4L)))),
    class = c("sjmisc_frq", "list"),
    print = "txt",
    encoding = "UTF-8"
    ),
    tolerance = 1e-4
  )
})



test_that("frq supports negated select helpers", {
  data(efc, package = "sjmisc")
  d <- efc[, c("e15relat", "e16sex", "c12hour", "barthtot")]
  frq_names <- function(...) {
    vapply(frq(d, ...), function(i) attr(i, "label"), character(1))
  }
  expected <- frq_names(c12hour, barthtot)

  expect_equal(frq_names(-starts_with("e")), expected)
  expect_equal(frq_names(-c(starts_with("e"))), expected)
  expect_equal(frq_names(-(e15relat:e16sex)), expected)
  expect_equal(frq_names(-c(e15relat, e16sex)), expected)
})

test_that("frq matches character value labels to the factor levels", {
  x <- factor(c("Male", "Female", "Male", "Male", "Female"),
              levels = c("Male", "Female", "Unknown"))
  attr(x, "labels") <- c(a = "Female", b = "Male", c = "Unknown")

  result <- frq(x, show.na = FALSE)[[1]]
  expect_equal(result$val, 1:3)
  expect_equal(result$label, c("b", "a", "c"))
  expect_equal(result$frq, c(3, 2, 0))
  expect_equal(result$cum.prc, c(60, 100, 100))

  df <- data.frame(x = x, weight = c(2, 3, 2, 1, 1))
  result <- frq(df, x, weights = weight, show.na = FALSE)[[1]]
  expect_equal(result$label, c("b", "a", "c"))
  expect_equal(result$frq, c(5, 4, 0))
})

test_that("frq combines observations with missing value labels into one row", {
  skip_if_not_installed("haven")
  x <- haven::labelled(
    c(1L, 2L, 1L, NA_integer_, NA_integer_, NA_integer_),
    c(Agreement = 1, Disagreement = 2,
      First = haven::tagged_na("c"), Refused = haven::tagged_na("a"))
  )

  result <- frq(x)[[1]]
  expect_equal(result$val, c(1, 2, NA))
  expect_equal(result$label, c("Agreement", "Disagreement", NA))
  expect_equal(result$frq, c(2, 1, 3))
  expect_equal(result$valid.prc, c(66.67, 33.33, NA))

  result <- frq(x, show.na = FALSE)[[1]]
  expect_equal(result$frq, c(2, 1))
})
