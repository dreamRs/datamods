
test_that("edit_data_ui works", {
  expect_is(edit_data_ui("ID"), "shiny.tag.list")
})


test_that("table_display works", {
  mydata <- iris
  mydata <- as.data.table(mydata)

  mydata[, .datamods_edit_update := as.character(seq_len(.N))]
  mydata[, .datamods_edit_delete := as.character(seq_len(.N))]
  mydata[, .datamods_id := seq_len(.N)]
  mydata <- table_display(mydata, colnames = NULL)

  expect_is(mydata, "reactable")
  expect_is(mydata, "htmlwidget")
  expect_length(mydata$x$tag$attribs$columns, 8)
  expect_equal(length(mydata$x$tag$attribs$columns), 8)
})


test_that("col_def_update works", {
  col_def_update <- col_def_update()
  expect_is(col_def_update, "colDef")
  expect_equal(col_def_update$name, "Update")
  expect_named(col_def_update, c('name', 'sortable', 'filterable', 'html', 'width'))
})


test_that("col_def_delete works", {
  col_def_delete <- col_def_delete()
  expect_is(col_def_delete, "colDef")
  expect_equal(col_def_delete$name, "Delete")
  expect_named(col_def_delete, c('name', 'sortable', 'filterable', 'html', 'width'))
})


test_that("btn_update works", {
  expect_is(btn_update("input"), "function")
  expect_is(btn_update("input")(1), "html")
  expect_is(btn_update("input")(1), "character")
})


test_that("btn_delete works", {
  expect_is(btn_delete("input"), "function")
  expect_is(btn_delete("input")(1), "html")
  expect_is(btn_delete("input")(1), "character")
})


test_that("confirmation_window works", {
  expect_is(confirmation_window(inputId = "input", title = "titre"), "shiny.tag")
})






test_that("edit_data_server: add a row in empty data with reactive update/delete", {
  shiny::testServer(
    edit_data_server,
    args = list(
      data_r = reactive(data.frame(x = numeric(0), y = character(0))),
      update = reactive(TRUE),
      delete = reactive(FALSE),
      use_notify = FALSE
    ),
    {
      data_init_r()
      session$setInputs(col_1 = 5, col_2 = "a", add_row = 1)
      res <- session$getReturned()()
      expect_identical(nrow(res), 1L)
      expect_identical(res$x, 5)
      expect_identical(res$y, "a")
    }
  )
})


test_that("edit_data_server: only_callback doesn't show a warning", {
  called <- FALSE
  notified <- NULL
  local_mocked_bindings(
    notification_warning = function(...) notified <<- "warning",
    notification_success = function(...) notified <<- "success"
  )
  shiny::testServer(
    edit_data_server,
    args = list(
      data_r = reactive(data.frame(x = 1)),
      only_callback = TRUE,
      callback_add = function(data, row) {
        called <<- TRUE
        TRUE
      }
    ),
    {
      data_init_r()
      session$setInputs(col_1 = 2, add_row = 1)
      expect_true(called)
      expect_identical(notified, "success")
      # data is not modified by the module
      expect_identical(nrow(session$getReturned()()), 1L)
    }
  )
})
