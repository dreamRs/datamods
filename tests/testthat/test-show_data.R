
test_that("show_data returns a grid outside Shiny", {
  grid <- show_data(iris, session = NULL)
  expect_is(grid, "htmlwidget")
})

test_that("show_data works in a Shiny session", {
  session <- shiny::MockShinySession$new()
  expect_error(show_data(iris, type = "modal", session = session), NA)
  expect_error(show_data(iris, type = "popup", session = session), NA)
  expect_error(show_data(iris, type = "winbox", session = session), NA)
})
