library(sjmisc)
data(iris)
data(efc)

if (requireNamespace("haven", quietly = TRUE) && requireNamespace("sjlabelled", quietly = TRUE)) {
  test_that("rec", {
    expect_equal(length(unique(rec(iris$Sepal.Length, rec = "lo:5=1;5.01:6.5=2;6.501:max=3", append = TRUE))), 3)
  })

  test_that("rec", {
    expect_equal(length(unique(rec(efc$c12hour, rec = "5=10;else=2"))), 3)
    expect_equal(length(unique(rec(efc$c12hour, rec = "5=10;else=2;NA=2"))), 2)
    expect_equal(length(unique(rec(efc$c82cop1, rec = "1,2=1; NA=9; else=copy"))), 4)
  })

  test_that("rec", {
    efc$c172code <- as.factor(efc$c172code)
    expect_is(rec(efc$c12hour, rec = "5=10;else=2", as.num = FALSE), "factor")
    expect_is(rec(efc$c172code, rec = "rev", as.num = TRUE), "numeric")
  })

  test_that("rec", {
    x <- c(1,2,3,NA)
    expect_equal(rec(x, rec = "1:3=NA;NA=1;else=2"), c(NA, NA, NA, 1))
    expect_equal(rec(x, rec = "1=NA;NA=1;else=copy"), c(NA, 2, 3, 1))
    expect_equal(rec(x, rec = "min=10;max=5;NA=9;else=copy"), c(10, 2, 5, 9))
  })

  test_that("rec", {
    skip_on_cran()
    expect_equal(
      unique(rec(iris, Petal.Length, rec = "lo:3=1;3.01:4.5=2;4.501:max=3", append = T, suffix = "")$Petal.Length),
      c(1, 3, 2)
    )
  })


  test_that("rec rev", {
    x <- c(1, 2, 3, 4, 1, 2, 3, 4)
    x <- sjlabelled::set_labels(x, labels = c("1" = "a", "2" = "b", "3" = "c"))
    expect_equal(
      rec(x, rec = "rev"),
      structure(c(4, 3, 2, 1, 4, 3, 2, 1), labels = c(c = 2, b = 3, a = 4))
    )


    x <- c(1, 2, 3, 4, 1, 2, 3, 4)
    x <- sjlabelled::set_labels(x, labels = c("1" = "a", "2" = "b", "3" = "c", "4" = "d"))
    expect_equal(
      rec(x, rec = "rev"),
      structure(c(4, 3, 2, 1, 4, 3, 2, 1), labels = c(d = 1, c = 2, b = 3, a = 4))
    )

    x <- c(1, 2, 3, 4, 1, 2, 3, 4)
    x <- sjlabelled::set_labels(x, labels = c("1" = "a", "2" = "b", "3" = "c", "4" = "d", "5" = "e"))
    expect_equal(
      rec(x, rec = "rev"),
      structure(c(5, 4, 3, 2, 5, 4, 3, 2), labels = c(e = 1, d = 2, c = 3, b = 4, a = 5))
    )
  }
  )
}

test_that("rec preserves internal spaces in replacement text", {
  expect_identical(
    rec("Any Disorder", rec = "Any Disorder = Any Mental Disorder"),
    "Any Mental Disorder"
  )

  input <- c("Category 1", "Category2", "Unspecified value")
  expect_identical(
    rec(input, rec = " Category     1 = New  value ; Category 2 = Another value ; else = copy "),
    c("New  value", "Another value", "Unspecified value")
  )
})

test_that("rec still accepts whitespace around numeric recode syntax", {
  expect_equal(
    rec(c(1.25, 1.5, 2, 3, 4, NA), rec = " min : 1.5 = 10 ; 3 : hi = 20 ; else = copy "),
    c(10, 10, 2, 20, 20, NA)
  )

  input <- structure(c(1, 2, 3), labels = c(First = 1, Second = 2, Third = 3))
  result <- rec(input, rec = " 2 = 20 ; else = copy ")
  expect_equal(as.numeric(result), c(1, 20, 3))
  expect_equal(
    attr(result, "labels")[c("First", "Second", "Third")],
    c(First = 1, Second = 20, Third = 3)
  )
})

test_that("rec overwrites columns by name and preserves their order", {
  data <- data.frame(first = c(1, 4, 2), middle = 5:7, last = c(9, 2, 1))
  rownames(data) <- c("a", "b", "c")
  result <- rec(data, last, first, rec = "1:3=99;else=copy", suffix = "")

  expect_identical(names(result), names(data))
  expect_identical(rownames(result), rownames(data))
  expect_equal(result$first, c(99, 4, 99))
  expect_equal(result$last, c(9, 99, 99))
  expect_identical(result$middle, data$middle)
})

test_that("rec handles explicit and implicit grouping keys during overwrite", {
  data <- dplyr::group_by(dplyr::as_tibble(mtcars), carb)
  result <- rec(data, dplyr::ends_with("b"), dplyr::ends_with("s"),
                rec = "0:3=99;else=copy", suffix = "")

  expected <- dplyr::mutate(data, carb = ifelse(carb <= 3, 99, carb), vs = 99)
  expect_identical(names(result), names(data))
  expect_equal(result$carb, expected$carb)
  expect_equal(result$vs, expected$vs)
  expect_equal(dplyr::group_data(result), dplyr::group_data(expected))

  result <- rec(data, vs, am, rec = "0:3=99;else=copy", suffix = "")
  expect_identical(names(result), names(data))
  expect_identical(result$carb, data$carb)
  expect_equal(result$vs, rep(99, nrow(data)))
  expect_equal(result$am, rep(99, nrow(data)))
  expect_equal(dplyr::group_data(result), dplyr::group_data(data))
})

test_that("rec preserves copied value labels alongside inline labels", {
  x <- structure(c(1, 2), labels = c(Yes = 1, No = 2, Other = 8))
  result <- rec(x, rec = "2=0[No];else=copy")

  expect_equal(
    result,
    structure(c(1, 0), labels = c(No = 0, Yes = 1, Other = 8))
  )
})

test_that("rec uses an inline label when its value also occurs unchanged", {
  x <- structure(c(0, 1, 2), labels = c(Zero = 0, Yes = 1, No = 2))
  result <- rec(x, rec = "2=0[No];else=copy")

  expect_equal(
    result,
    structure(c(0, 1, 0), labels = c(No = 0, Yes = 1))
  )
})

test_that("rec ranges with min or max are empty when no value falls into them", {
  x <- c(NA_real_, NA_real_)
  expect_warning(
    result <- rec(x, rec = "1259:max=0; else=copy"),
    "no non-missing values"
  )
  expect_equal(result, x)

  expect_warning(
    result <- rec(x, rec = "min:3=1; NA=9; else=copy"),
    "no non-missing values"
  )
  expect_equal(result, c(9, 9))

  expect_equal(rec(600, rec = "0:1258.99=1; 1259:max=0; else=NA"), 1)
  expect_equal(rec(c(5, 6), rec = "min:3=1; else=0"), c(0, 0))

  # explicit ranges with reversed bounds remain an error
  expect_error(rec(1:3, rec = "3:1=0"), "Syntax error")

  d <- data.frame(g = c(1, 1, 2, 2), x = c(1300, 500, NA, NA))
  result <- suppressWarnings(
    dplyr::mutate(
      dplyr::group_by(d, g),
      y = rec(x, rec = "0:1258.99=1; 1259:max=0; else=NA")
    )
  )
  expect_equal(result$y, c(0, 1, NA, NA))

  # rowwise data frames recode each value on its own (#131)
  d <- dplyr::rowwise(data.frame(x = c(2400, 1538.46, NA, 600)))
  result <- suppressWarnings(
    dplyr::mutate(
      d,
      y = rec(x, rec = "0:1258.99=1 [below]; 1259:max=0 [above]; else=NA")
    )
  )
  expect_equal(as.vector(result$y), c(0, 0, NA, 1))
})

test_that("rec ranges up to max include the maximum value", {
  expect_equal(rec(c(0.1, 0.1 + 0.2), rec = "0.2:max=1; else=0"), c(0, 1))
  expect_equal(rec(c(0.1, 0.1 + 0.2), rec = "min:0.2=1; else=0"), c(1, 0))
})

test_that("rec keeps positional value labels alongside tagged missing labels", {
  skip_if_not_installed("haven")

  x <- haven::labelled(
    c(1, 2, 3, 95),
    c(Declined = haven::tagged_na("r"))
  )
  labels <- c("No", "Yes")
  result <- rec(x, rec = "1=1; 2,3,95=0; else =NA", as.num = FALSE,
                val.labels = labels)
  expect_identical(levels(result), c("0", "1"))
  expect_identical(sjlabelled::get_labels(result), labels)
  frequencies <- frq(result, show.na = FALSE)[[1]]
  expect_identical(frequencies$label, labels)
  expect_equal(frequencies$frq, c(3, 1))

  x <- haven::labelled(
    c(1, 2, 3, 95, NA, haven::tagged_na("r")),
    c(Declined = haven::tagged_na("r"))
  )
  result <- rec(x, rec = "1=1; 2,3,95=0; else=copy", val.labels = labels)
  expect_identical(sjlabelled::get_labels(result), labels)
  expect_identical(sjlabelled::get_na(result, as.tag = TRUE), c(Declined = "NA(r)"))
  expect_identical(haven::na_tag(result), haven::na_tag(x))
})
