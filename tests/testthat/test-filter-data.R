
test_that("filter_data_ui works", {
  expect_is(filter_data_ui("ID"), "shiny.tag.list")
})


test_that("create_filters works", {

  filters <- create_filters(iris, session = list(ns = identity))

  expect_length(filters, 3)
  expect_named(filters, c("ui", "filters_id", "filters_na_id"))

  expect_is(filters$ui, "shiny.tag")

  expect_length(filters$filters_id, ncol(iris))
  expect_equal(length(filters$ui$children[[1]]), length(filters$filters_id))
  expect_equal(length(filters$filters_id), length(filters$filters_na_id))
})


test_that("create_filters with options works", {

  filters <- create_filters(iris, vars = names(iris)[1:3], widget_num = "range", session = list(ns = identity))

  expect_length(filters, 3)
  expect_named(filters, c("ui", "filters_id", "filters_na_id"))

  expect_is(filters$ui, "shiny.tag")

  expect_length(filters$filters_id, 3)
  expect_equal(length(filters$ui$children[[1]]), length(filters$filters_id))
  expect_equal(length(filters$filters_id), length(filters$filters_na_id))
})


test_that("create_filters with dates and ids works", {

  mydata <- data.frame(
    date = seq(as.Date("2021-01-01"), by = "1 month", length.out = 12),
    name = month.name,
    num = rep(c(1, 2), each = 6)
  )

  filters <- create_filters(mydata, session = list(ns = identity))

  expect_length(filters, 3)
  expect_named(filters, c("ui", "filters_id", "filters_na_id"))

  expect_is(filters$ui, "shiny.tag")

  expect_length(filters$filters_id, 2)
  expect_equal(length(filters$ui$children[[1]]), length(filters$filters_id))
  expect_equal(length(filters$filters_id), length(filters$filters_na_id))
})


test_that("create_filters with dates and ids works (bis)", {

  mydata <- data.frame(
    date = seq(as.Date("2021-01-01"), by = "1 month", length.out = 12),
    name = month.name,
    num = rep(c(1, 2), each = 6)
  )

  filters <- create_filters(mydata, widget_date = "range", session = list(ns = identity))

  expect_length(filters, 3)
  expect_named(filters, c("ui", "filters_id", "filters_na_id"))

  expect_is(filters$ui, "shiny.tag")

  expect_length(filters$filters_id, 2)
  expect_equal(length(filters$ui$children[[1]]), length(filters$filters_id))
  expect_equal(length(filters$filters_id), length(filters$filters_na_id))
})


test_that("make_expr_filter works", {

  filter_inputs <- lapply(
    X = iris,
    FUN = function(x) {
      sort(sample(unique(x), 2))
    }
  )
  filter_nas <- lapply(
    X = iris,
    FUN = function(x) {
      sample(c(TRUE, FALSE), 2)
    }
  )

  filters <- make_expr_filter(
    filters = filter_inputs,
    filters_na = filter_nas,
    data = iris,
    data_name = "iris"
  )

  expect_length(filters, 2)
  expect_named(filters, c("expr_dplyr", "expr"))

  expect_is(filters$expr_dplyr, "call")
  expect_is(filters$expr, "call")
})


test_that("make_expr_filter with dates works", {

  mydata <- data.frame(
    date = seq(as.Date("2021-01-01"), by = "1 month", length.out = 12),
    name = month.name,
    num = rep(c(1, 2), each = 6)
  )

  filter_inputs <- lapply(
    X = mydata,
    FUN = function(x) {
      sort(sample(unique(x), 2))
    }
  )
  filter_nas <- lapply(
    X = mydata,
    FUN = function(x) {
      sample(c(TRUE, FALSE), 2)
    }
  )

  filters <- make_expr_filter(
    filters = filter_inputs,
    filters_na = filter_nas,
    data = mydata,
    data_name = "mydata"
  )

  expect_length(filters, 2)
  expect_named(filters, c("expr_dplyr", "expr"))

  expect_is(filters$expr_dplyr, "call")
  expect_is(filters$expr, "call")
})


test_that("make_expr_filter handles NA in dates", {

  mydata <- data.frame(
    date = as.Date(c("2021-01-01", NA, "2021-06-01", "2021-12-01"))
  )
  data_range <- range(pretty(mydata$date))

  # range not modified, NA not allowed: NA are removed
  filters <- make_expr_filter(
    filters = list(date = data_range),
    filters_na = list(date = FALSE),
    data = mydata,
    data_name = "mydata"
  )
  res <- mydata[rlang::eval_tidy(filters$expr, data = mydata) %in% TRUE, , drop = FALSE]
  expect_false(anyNA(res$date))
  expect_identical(nrow(res), 3L)

  # range modified, NA allowed: NA are kept
  filters <- make_expr_filter(
    filters = list(date = as.Date(c("2021-01-01", "2021-07-01"))),
    filters_na = list(date = TRUE),
    data = mydata,
    data_name = "mydata"
  )
  res <- mydata[rlang::eval_tidy(filters$expr, data = mydata) %in% TRUE, , drop = FALSE]
  expect_identical(nrow(res), 3L)
  expect_identical(sum(is.na(res$date)), 1L)

  # range modified, NA not allowed: NA are removed
  filters <- make_expr_filter(
    filters = list(date = as.Date(c("2021-01-01", "2021-07-01"))),
    filters_na = list(date = FALSE),
    data = mydata,
    data_name = "mydata"
  )
  res <- mydata[rlang::eval_tidy(filters$expr, data = mydata) %in% TRUE, , drop = FALSE]
  expect_identical(nrow(res), 2L)
  expect_false(anyNA(res$date))
})


test_that("make_expr_filter keeps blank values when all choices are selected", {

  mydata <- data.frame(
    x = c("a", " ", "b", "", "a"),
    stringsAsFactors = FALSE
  )
  # choices as created by create_filters()
  choices <- c("a", "b", .empty_field_char)

  filters <- make_expr_filter(
    filters = list(x = choices),
    filters_na = list(x = TRUE),
    data = mydata,
    data_name = "mydata"
  )
  expect_null(filters$expr)

  filters <- make_expr_filter(
    filters = list(x = c("a", "b")),
    filters_na = list(x = TRUE),
    data = mydata,
    data_name = "mydata"
  )
  res <- mydata[rlang::eval_tidy(filters$expr, data = mydata) %in% TRUE, , drop = FALSE]
  expect_identical(res$x, c("a", "b", "a"))
})


test_that("make_expr_filter ignores empty numeric bounds", {
  filters <- make_expr_filter(
    filters = list(Sepal.Length = c(NA, 5)),
    filters_na = list(Sepal.Length = TRUE),
    data = iris,
    data_name = "iris"
  )
  res <- iris[rlang::eval_tidy(filters$expr, data = iris) %in% TRUE, , drop = FALSE]
  expect_true(all(res$Sepal.Length <= 5))
  expect_identical(nrow(res), sum(iris$Sepal.Length <= 5))
})


test_that("create_filters uses defaults with variable names", {
  mydata <- data.frame(
    num = c(1, 5, 10),
    chr = c("a", "b", "c")
  )
  filters <- create_filters(
    data = mydata,
    vars = list("Numeric var" = "num", "Character var" = "chr"),
    defaults = list(num = c(2, 8), chr = "b"),
    drop_ids = FALSE,
    widget_char = "select",
    session = list(ns = identity)
  )
  html <- as.character(filters$ui)
  expect_true(grepl('data-from="2"', html, fixed = TRUE))
  expect_true(grepl('data-to="8"', html, fixed = TRUE))
  expect_true(grepl('<option value="b" selected>', html, fixed = TRUE))
})
