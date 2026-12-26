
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

test_that("select_group_ui sanitizes inputIds with spaces or special characters", {
  ui <- select_group_ui(
    id = "ID",
    params = list(
      list(inputId = "manufacturer", label = "Manufacturer:"),
      list(inputId = "Model with space", label = "Model with space:")
    )
  )
  html <- as.character(ui)
  ids <- regmatches(html, gregexpr('id="[^"]+"', html))[[1]]
  expect_true(length(ids) > 0)
  expect_false(any(grepl("\\s", ids)))
  expect_true(any(grepl(make_select_id("Model with space"), ids, fixed = TRUE)))
})

test_that("select_group_server works with column names containing spaces and NAs", {
  df <- data.frame(
    manufacturer = c("audi", "audi", "honda", "honda"),
    `Model with space` = c("a4 quattro", NA_character_, NA_character_, "civic"),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  model_id <- make_select_id("Model with space")

  shiny::testServer(
    select_group_server,
    args = list(
      data_r = reactive(df),
      vars_r = reactive(c("manufacturer", "Model with space")),
      selected_r = reactive(list(`Model with space` = "a4 quattro"))
    ),
    {
      session$setInputs(manufacturer = NULL)
      do.call(session$setInputs, stats::setNames(list("a4 quattro"), model_id))
      res <- session$getReturned()()
      expect_identical(nrow(res), 1L)
      expect_identical(attr(res, "inputs")[["Model with space"]], "a4 quattro")

      do.call(session$setInputs, stats::setNames(list(NULL), model_id))
      expect_identical(nrow(session$getReturned()()), 4L)
    }
  )
})

test_that("select_group_server preserves data.frame structure for single-column data", {
  df <- data.frame(`Col with space` = c("a", "b", NA_character_), check.names = FALSE)
  col_id <- make_select_id("Col with space")

  shiny::testServer(
    select_group_server,
    args = list(
      data_r = df,
      vars_r = "Col with space"
    ),
    {
      do.call(session$setInputs, stats::setNames(list("a"), col_id))
      res <- session$getReturned()()
      expect_s3_class(res, "data.frame")
      expect_identical(nrow(res), 1L)
      expect_identical(ncol(res), 1L)
    }
  )
})
