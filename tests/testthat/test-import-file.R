test_that("import_file_ui works", {
  expect_is(import_file_ui("ID"), "shiny.tag")
})

test_that("import_file_server works", {
  shiny::testServer(import_file_server, {
    session$setInputs(sheet = 0) #to bypass ignoreInit = TRUE
    session$setInputs(
      file = data.frame(
        datapath = system.file("extdata", "mtcars.csv", package = "datamods"),
        stringsAsFactors = FALSE
      ),
      sheet = 0,
      skip_rows = 0,
      confirm = 0,
      dec = ".",
      encoding = "UTF-8",
      na_label = ",NA"
    )
    expect_is(imported_rv$data, "data.frame")
    expect_is(session$getReturned()$data(), "data.frame")
  })
})


test_that("import_file_server works with read_fns and uppercase extension", {
  shiny::testServer(
    import_file_server,
    args = list(
      trigger_return = "change",
      read_fns = list(CSV = function(file) data.frame(x = 1:3))
    ),
    {
      session$setInputs(sheet = 0) #to bypass ignoreInit = TRUE
      session$setInputs(
        file = data.frame(
          name = "mtcars.csv",
          datapath = system.file("extdata", "mtcars.csv", package = "datamods"),
          stringsAsFactors = FALSE
        ),
        skip_rows = 0,
        dec = ".",
        encoding = "UTF-8",
        na_label = ",NA"
      )
      expect_identical(nrow(session$getReturned()$data()), 3L)
      code <- deparse(session$getReturned()$code())
      expect_true(grepl("read_fns[[\"CSV\"]]", code, fixed = TRUE))
    }
  )
})

test_that("is_excel is case insensitive", {
  expect_true(is_excel("data.XLSX"))
  expect_true(is_excel("data.xls"))
  expect_false(is_excel("data.csv"))
})
