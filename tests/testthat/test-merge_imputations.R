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
