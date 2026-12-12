test_that("import_url_ui works", {
  expect_is(import_url_ui("ID"), "shiny.tag")
})

test_that("import_url_server works with json", {
  testthat::skip_on_cran()
  testthat::skip_if_offline()
  shiny::testServer(import_url_server, {
    session$setInputs(link = 0) #to bypass ignoreInit = TRUE
    session$setInputs(
      link = "https://raw.githubusercontent.com/dreamRs/datamods/master/inst/extdata/mtcars.json",
      confirm = 0
    )
    session$elapse(2000) # link is debounced
    session$setInputs(confirm = 1)
    expect_is(imported_rv$data, "data.frame")
    expect_is(session$getReturned()$data(), "data.frame")
  })
})

test_that("import_url_server works with csv", {
  testthat::skip_on_cran()
  testthat::skip_if_offline()
  shiny::testServer(import_url_server, {
    session$setInputs(link = 0) #to bypass ignoreInit = TRUE
    session$setInputs(
      link = "https://raw.githubusercontent.com/dreamRs/datamods/master/inst/extdata/mtcars.csv",
      confirm = 0
    )
    session$elapse(2000) # link is debounced
    session$setInputs(confirm = 1)
    expect_is(imported_rv$data, "data.frame")
    expect_is(session$getReturned()$data(), "data.frame")
  })
})

test_that("import_url_server works with shortened URL", {
  testthat::skip_on_cran()
  testthat::skip_if_offline()
  shiny::testServer(import_url_server, {
    session$setInputs(link = 0) #to bypass ignoreInit = TRUE
    session$setInputs(
      link = "https://tinyurl.com/datamodsjson",
      confirm = 0
    )
    session$elapse(2000) # link is debounced
    session$setInputs(confirm = 1)
    expect_is(imported_rv$data, "data.frame")
    expect_is(session$getReturned()$data(), "data.frame")
  })
})



test_that("import_url_server refuses local files", {
  shiny::testServer(import_url_server, {
    session$setInputs(
      link = system.file("extdata", "mtcars.csv", package = "datamods")
    )
    session$elapse(2000)
    expect_identical(temporary_rv$status, "error")
    expect_null(temporary_rv$data)
  })
})

test_that("is_valid_url works", {
  expect_true(is_valid_url("https://raw.githubusercontent.com/dreamRs/datamods/master/inst/extdata/mtcars.csv"))
  expect_true(is_valid_url("http://example.com/data.json?raw=true"))
  expect_false(is_valid_url("/etc/passwd"))
  expect_false(is_valid_url("C:/Users/data.csv"))
  expect_false(is_valid_url("file:///home/user/data.csv"))
  expect_false(is_valid_url("https://example.com/data.rds"))
  expect_false(is_valid_url(NULL))
})
