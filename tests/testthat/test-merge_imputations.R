if (require("testthat") && require("sjmisc") && require("mice") && require("nnet")) {
  data(iris)
  iris$Species[round(runif(5, 1, 150))] <- NA
  imp <- mice(iris)

  test_that("merge_imputations", {
    merge_imputations(iris, imp)
  })

  test_that("merge_imputations works with a single imputation", {
    d <- mice::nhanes
    d$g <- factor(rep(c("a", "b", "b", "a", "b"), 5))
    d$g[2] <- NA
    imp <- mice(d, m = 1, maxit = 1, printFlag = FALSE, seed = 1)
    out <- merge_imputations(d, imp)
    expect_false(anyNA(out))
    expect_identical(ncol(out), 4L)
  })
}

test_that("merge_imputations uses variable names from active mice blocks", {
  skip_if_not_installed("mice")
  dat <- data.frame(
    id = 1:7,
    first = c(NA, 2.5, 5, 1, 7, 8, 7),
    second = c(9.5, NA, 5, 4, 7, 10, 7),
    third = c(10, 2, 4, NA, 8, 9, 4)
  )
  imp <- mice::mice(
    dat,
    blocks = list(combined = c("second", "first"), hold = "third"),
    method = c(combined = "mean", hold = ""),
    m = 2, maxit = 1, printFlag = FALSE, seed = 1
  )
  expected <- mice::complete(imp)[c("first", "second")]
  expect_false(anyNA(expected))
  expect_equal(merge_imputations(dat, imp), expected)
  expect_equal(
    merge_imputations(dat, imp, ori = dat),
    cbind(dat, first_imp = expected$first, second_imp = expected$second)
  )
})
