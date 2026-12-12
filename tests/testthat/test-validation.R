test_that("validation_ui works", {
  expect_is(validation_ui("ID"), "shiny.tag.list")
  expect_is(validation_ui("ID", display = "inline"), "shiny.tag.list")
})

# test_that("validation_server works", {
#   rv <- shiny::reactiveVal(cars)
#   shiny::testServer(
#     validation_server,
#     args = list(
#       data = rv,
#       n_row = ~ . > 20,
#       n_col = ~ . >= 3,
#       rules = validate::validator(
#         speed >= 0
#         , dist >= 0
#         , speed/dist <= 1.5
#       )
#     ), {
#       rv(cars)
#       expect_is(valid_ui$x, "shiny.tag")
#       expect_is(valid_rv$status, "character")
#     }
#   )
# })


test_that("check_data handles non-logical or NA results", {
  expect_warning(res <- check_data(iris, n_row = ~ NA))
  expect_false(res$nrows)
  expect_warning(res <- check_data(iris, n_row = ~ c(TRUE, FALSE)))
  expect_false(res$nrows)
  expect_true(check_data(iris, n_row = ~ . > 10)$nrows)
})


test_that("get_bs_version works outside a Shiny session", {
  expect_identical(get_bs_version(), 3)
  bslib_theme <- bslib::bs_theme(version = 5)
  op <- options(bslib_theme = bslib_theme)
  on.exit(options(op))
  expect_identical(get_bs_version(), 5)
})
