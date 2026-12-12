test_that("format_ragged suppresses only repeated row prefixes", {
  x <- data.frame(
    site = factor(c(
      "North",
      "North",
      "North",
      "North",
      "South",
      "South",
      "North"
    )),
    visit = c(1, 1, 2, 2, 2, 2, 1),
    score = c(10, 10, 10, 12, 12, 12, 10),
    row.names = letters[1:7]
  )

  expect_identical(
    format_ragged(x),
    data.frame(
      site = c("North", "", "", "", "South", "", "North"),
      visit = c("1", "", "2", "", "2", "", "1"),
      score = c("10", "", "10", "12", "12", "", "10"),
      row.names = letters[1:7],
      stringsAsFactors = FALSE
    )
  )
})

test_that("format_ragged handles missing groups and empty frames", {
  x <- data.frame(group = c(NA, NA, "NA"), value = c(4, 4, 4))
  expect_identical(format_ragged(x)$group, c(NA_character_, "", "NA"))
  expect_identical(format_ragged(x)$value, c("4", "", "4"))
  expect_identical(format_ragged(x[0, ])$value, character())
  expect_identical(format_ragged(x[1, ])$value, "4")
})
