test_that("import_globalenv_ui works", {
  expect_is(import_globalenv_ui("ID"), "shiny.tag")
})

test_that("import_globalenv_server works", {
  data(mtcars)
  shiny::testServer(import_globalenv_server, {
    session$setInputs(data = 0) #to bypass ignoreInit = TRUE
    session$setInputs(
      data = "mtcars",
      confirm = 0
    )
    expect_equal(imported_rv$name, input$data)
    expect_equal(session$getReturned()$name(), input$data)
    expect_is(imported_rv$data, "data.frame")
    expect_is(session$getReturned()$data(), "data.frame")

    session$setInputs(env = "datasets")
    session$setInputs(data = "faithful", confirm = 1)
    expect_is(session$getReturned()$data(), "data.frame")
    expect_equivalent(session$getReturned()$data(), faithful)
  })
})


test_that("get_dimensions works", {
  expect_null(get_dimensions(NULL))

  mydata <- mtcars
  mydata2 <- mtcars
  expect_is(get_dimensions("mydata"), "character")
  expect_length(get_dimensions(c("mydata", "mydata2")), 2)

  mylist <- list(a = 1)
  expect_identical(unname(get_dimensions("mylist")), "Not a data.frame")
})


test_that("list_pkg_data works", {
  expect_null(list_pkg_data("not.a.package"))
  expect_is(list_pkg_data("datasets"), "character")
})



test_that("get_env_data: package dataset takes precedence over object in environment", {
  env <- new.env()
  assign("iris", head(iris, 2), envir = env)
  obj <- "iris"
  attr(obj, "package") <- "datasets"
  expect_identical(nrow(get_env_data(obj, env = env)), 150L)
  expect_identical(nrow(get_env_data("iris", env = env)), 2L)
})


test_that("get_data_packages uses cache", {
  pkgs <- get_data_packages(use_cache = FALSE)
  expect_true("datasets" %in% pkgs)
  expect_identical(get_data_packages(), pkgs)
})


test_that("get_dimensions caches dimensions of package datasets", {
  objs <- c("iris", "mtcars")
  attr(objs, "package") <- "datasets"
  dims <- get_dimensions(objs)
  expect_length(dims, 2)
  expect_true(grepl("150", dims[[1]]))
  expect_identical(.datamods_cache$dims[["datasets::iris"]], c(150L, 5L))
  expect_identical(get_dimensions(objs), dims)
})
