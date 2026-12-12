
test_that("cut_variable_server keeps previous cuts", {
  shiny::testServer(
    cut_variable_server,
    args = list(data_r = reactive(data.frame(a = 1:100, b = 101:200))),
    {
      session$setInputs(
        hidden = "init",
        variable = "a",
        n_breaks = 4,
        method = "quantile",
        include_lowest = TRUE,
        right = FALSE
      )
      session$setInputs(create = 1)
      session$setInputs(variable = "b")
      session$setInputs(create = 2)
      res <- session$getReturned()()
      expect_true(all(c("a_cut", "b_cut") %in% names(res)))
      expect_true(!is.null(attr(res, "code")))
    }
  )
})

test_that("cut_variable_server works with duplicated breaks", {
  shiny::testServer(
    cut_variable_server,
    args = list(data_r = reactive(data.frame(a = c(rep(0, 90), 1:10)))),
    {
      session$setInputs(
        hidden = "init",
        variable = "a",
        n_breaks = 4,
        method = "quantile",
        include_lowest = TRUE,
        right = FALSE
      )
      session$setInputs(create = 1)
      res <- session$getReturned()()
      expect_true(hasName(res, "a_cut"))
      expect_is(res$a_cut, "factor")
    }
  )
})
