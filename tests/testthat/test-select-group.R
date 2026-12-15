
test_that("select_group_ui works", {
  ui <- select_group_ui(
    id = "ID",
    params = list(
      list(inputId = "Species", label = "Species:"),
      list(inputId = "Sepal.Width", label = "Sepal.Width:")
    )
  )
  expect_is(ui, "shiny.tag")
})

test_that("select_group_server filters data", {
  shiny::testServer(
    select_group_server,
    args = list(
      data_r = reactive(iris),
      vars_r = reactive(c("Species", "Sepal.Width"))
    ),
    {
      session$setInputs(Species = NULL, Sepal.Width = NULL)
      expect_identical(nrow(session$getReturned()()), 150L)
      session$setInputs(Species = "setosa")
      res <- session$getReturned()()
      expect_identical(nrow(res), 50L)
      expect_identical(attr(res, "inputs")$Species, "setosa")
      session$setInputs(Sepal.Width = 3)
      expect_identical(nrow(session$getReturned()()), sum(iris$Species == "setosa" & iris$Sepal.Width == 3))
    }
  )
})

test_that("select_group_server works with a non-reactive data.frame", {
  shiny::testServer(
    select_group_server,
    args = list(data_r = iris, vars_r = "Species"),
    {
      session$setInputs(Species = c("setosa", "virginica"))
      expect_identical(nrow(session$getReturned()()), 100L)
    }
  )
})
