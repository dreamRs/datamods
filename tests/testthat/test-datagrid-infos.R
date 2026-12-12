
test_that("most_common works", {
  expect_identical(most_common(c("b", "a", "b", NA, NA, NA)), "b")
  expect_identical(most_common(c("b", "a")), "a")
  expect_null(most_common(c(NA_character_, NA_character_)))
})

test_that("construct_col_summary works", {
  mydata <- data.frame(
    chr = c("a", "b", "b", NA),
    fct = factor(c("x", "y", "x", NA)),
    num = c(1, 2, 3, NA),
    date = Sys.Date() + 0:3,
    stringsAsFactors = FALSE
  )
  summary <- construct_col_summary(mydata)
  expect_named(summary$columnContent, names(mydata))
  html <- as.character(summary$columnContent$chr$template)
  expect_true(grepl("b", html))
})

test_that("construct_col_summary escapes quotes in labels", {
  op <- options("datamods.i18n" = list("Unique:" = "Nombre d'uniques :"))
  on.exit(options(op))
  summary <- suppressWarnings(construct_col_summary(data.frame(x = c("a", "b"))))
  js <- paste(summary$columnContent$x$template, collapse = "")
  expect_true(grepl("Nombre d\\'uniques", js, fixed = TRUE))
})
