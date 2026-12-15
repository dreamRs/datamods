
test_that("update_factor_server keeps previous updates and generates code", {
  mydata <- data.frame(
    x = factor(c("a", "b", "c", "a")),
    y = factor(c("u", "v", "u", "v"))
  )
  shiny::testServer(
    update_factor_server,
    args = list(data_r = reactive(mydata)),
    {
      session$setInputs(hidden = "init", variable = "x", new_var = FALSE)
      session$setInputs(grid_data = list(Var1 = c("c", "b", "a"), Freq = c(1, 1, 2)))
      session$setInputs(create = 1)
      session$setInputs(variable = "y")
      session$setInputs(grid_data = list(Var1 = c("v", "u"), Freq = c(2, 2)))
      session$setInputs(create = 2)
      res <- session$getReturned()()
      expect_identical(levels(res$x), c("c", "b", "a"))
      expect_identical(levels(res$y), c("v", "u"))
      expect_true(!is.null(attr(res, "code")))
    }
  )
})

test_that("update_factor_server sorts levels alphabetically", {
  mydata <- data.frame(x = factor(c("a", "b", "c"), levels = c("b", "c", "a")))
  shiny::testServer(
    update_factor_server,
    args = list(data_r = reactive(mydata)),
    {
      session$setInputs(hidden = "init", variable = "x")
      session$setInputs(sort_levels = 1)
      expect_identical(as.character(rv$data_grid$Var1), c("a", "b", "c"))
      session$setInputs(sort_levels = 2)
      expect_identical(as.character(rv$data_grid$Var1), c("c", "b", "a"))
    }
  )
})
