test_that("merge_imputations can retain the full original data frame", {
  skip_if_not_installed("mice")
  dat <- data.frame(
    id = c(10L, 20L, 30L, 40L, 50L, 60L),
    score = c(NA, 3.5, 1.2, 4.3, 0.1, 2.3),
    group = factor(c("a", "b", "a", "b", "a", "b")),
    row.names = letters[1:6]
  )
  imp <- mice::mice(
    dat, method = c("", "mean", ""), m = 2, maxit = 1,
    printFlag = FALSE, seed = 7
  )

  partial <- merge_imputations(dat, imp)
  expect_identical(names(partial), "score")
  expect_identical(names(merge_imputations(dat, imp, ori = dat)), c(names(dat), "score_imp"))

  full <- merge_imputations(dat, imp, keep.all = TRUE)
  expected <- dat
  expected$score[1] <- mean(dat$score, na.rm = TRUE)
  expect_identical(full, expected)
  expect_error(
    merge_imputations(dat, imp, ori = dat, keep.all = TRUE),
    "`keep.all` requires `ori = NULL`",
    fixed = TRUE
  )

  skip_if_not_installed("ggplot2")
  out <- suppressWarnings(merge_imputations(dat, imp, keep.all = TRUE, summary = "sd"))
  expect_s3_class(out, "sj_merge.imp")
  expect_identical(out$data, expected)
  expect_identical(names(out$summary), "score")
})

test_that("keep.all can return data with no imputed columns", {
  skip_if_not_installed("mice")
  dat <- data.frame(id = c(1L, 3L, 2L), score = c(2.2, 7.4, 4.5))
  imp <- mice::mice(dat, m = 1, maxit = 0, printFlag = FALSE, seed = 7)
  expect_identical(merge_imputations(dat, imp, keep.all = TRUE), dat)
})
