test_that("import_copypaste_ui works", {
  expect_is(import_copypaste_ui("ID"), "shiny.tag")
})

test_that("import_copypaste_server works", {
  shiny::testServer(import_copypaste_server, {
    session$setInputs(data_pasted = 0) #to bypass ignoreInit = TRUE
    session$setInputs(
      data_pasted =
      "x y z
      1 2 3",
      confirm = 0
    )
    expect_is(imported_rv$data, "data.frame")
    expect_is(session$getReturned()$data(), "data.frame")
  })
})

test_that("import_copypaste_server doesn't crash with 0 row data and i18n set", {
  op <- options("datamods.i18n" = "fr")
  on.exit(options(op))
  shiny::testServer(import_copypaste_server, {
    session$setInputs(data_pasted = 0) #to bypass ignoreInit = TRUE
    session$setInputs(data_pasted = "x,y,z\n")
    expect_identical(temporary_rv$status, "error")
    expect_null(temporary_rv$data)
  })
})

test_that("get_error_message works", {
  expect_identical(get_error_message(try(stop("boom"), silent = TRUE)), "boom")
  expect_is(get_error_message(data.frame()), "character")
})

test_that("import_copypaste_server: reset clears returned data", {
  reset <- reactiveVal(NULL)
  shiny::testServer(import_copypaste_server, args = list(reset = reset), {
    session$setInputs(data_pasted = 0) #to bypass ignoreInit = TRUE
    session$setInputs(data_pasted = "x,y\n1,2", confirm = 1)
    expect_is(session$getReturned()$data(), "data.frame")
    expect_identical(session$getReturned()$name(), "clipboard_data")
    reset(1)
    session$flushReact()
    expect_null(session$getReturned()$data())
  })
})
