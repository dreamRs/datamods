
test_that("try_compute_column creates a column", {
  rv <- new.env()
  rv$data <- data.frame(x = 1:3, g = c("a", "a", "b"))
  try_compute_column("x * 2", name = "y", rv = rv, allowed_operations = list_allowed_operations())
  expect_identical(rv$data$y, c(2, 4, 6))
  try_compute_column("sum(x)", name = "z", rv = rv, allowed_operations = list_allowed_operations(), by = "g")
  expect_identical(rv$data$z, c(3L, 3L, 3L))
  expect_true(!is.null(attr(rv$data, "code")))
})

test_that("try_compute_column can't access objects outside data", {
  secret_value <- "my-secret"
  assign("secret_value_global", "my-secret", envir = globalenv())
  on.exit(rm("secret_value_global", envir = globalenv()))
  rv <- new.env()
  rv$data <- data.frame(x = 1:3)
  try_compute_column("paste(secret_value_global)", name = "y", rv = rv, allowed_operations = list_allowed_operations())
  expect_null(rv$data$y)
  try_compute_column("paste(allowed_operations)", name = "y", rv = rv, allowed_operations = list_allowed_operations())
  expect_null(rv$data$y)
  try_compute_column("paste0(rv)", name = "y", rv = rv, allowed_operations = list_allowed_operations())
  expect_null(rv$data$y)
})

test_that("try_compute_column refuses not allowed functions", {
  rv <- new.env()
  rv$data <- data.frame(x = 1:3)
  try_compute_column("system('ls')", name = "y", rv = rv, allowed_operations = list_allowed_operations())
  expect_null(rv$data$y)
  try_compute_column("base::nchar(x)", name = "y", rv = rv, allowed_operations = list_allowed_operations())
  expect_null(rv$data$y)
})

test_that("col_type works", {
  expect_identical(
    col_type(data.frame(a = 1:3, b = letters[1:3], c = Sys.Date() + 0:2, d = I(list(1, 2, 3)))),
    c("continuous", "discrete", "time", "discrete")
  )
  expect_identical(col_type(list(1)), "other")
})

test_that("name_in_expr and escape_js_string work", {
  expect_identical(name_in_expr("x"), "x")
  expect_identical(name_in_expr("my var"), "`my var`")
  expect_identical(name_in_expr("a`b"), "`a\\`b`")
  expect_identical(escape_js_string("l'a"), "l\\'a")
  # single quote is escaped for JavaScript (then for HTML)
  expect_true(grepl("`it\\&#39;s`", as.character(btn_column("it's", "discrete", "id")), fixed = TRUE))
})
