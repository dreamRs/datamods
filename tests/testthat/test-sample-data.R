
test_that("sample_n and sample_prop work", {
  expect_identical(nrow(sample_n(iris, 25)), 25L)
  expect_identical(nrow(sample_prop(iris, 10)), 15L)
  expect_identical(nrow(sample_prop(iris, 0)), 0L)
})

test_that("sample_ui works", {
  expect_is(sample_ui("ID"), "shiny.tag.list")
})

test_that("sample_server works", {
  shiny::testServer(
    sample_server,
    args = list(data_r = reactive(head(iris, 5))),
    {
      # slider not yet updated with number of rows (default value is 10)
      session$setInputs(choice = "number of rows", number_rows = 10, proportion_rows = 100)
      expect_identical(nrow(sample_r()), 5L)
      session$setInputs(number_rows = 2)
      expect_identical(nrow(sample_r()), 2L)
      session$setInputs(choice = "proportion of rows", proportion_rows = 40)
      expect_identical(nrow(sample_r()), 2L)
    }
  )
})
