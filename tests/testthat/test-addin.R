context("Test addins")

test_that("static label browser", {
  expect_error(dt <- label_browser_static(), "No data frame")
  data('bfi')
  expect_silent(dt <- label_browser_static())
  expect_identical(class(dt), c("datatables", "htmlwidget"))
  expect_equal(nrow(dt$x$data), ncol(bfi))
  expect_silent(dt <- label_browser_static(bfi))
  expect_identical(class(dt), c("datatables", "htmlwidget"))
  expect_equal(nrow(dt$x$data), ncol(bfi))
  expect_equal(ncol(dt$x$data), 3)
})


# library(shinytest)
#
#
# # recordTest("tests/testthat/codebook_browser/")
#
# test_that("codebook browser", {
#   skip_on_cran()
#   expect_pass(testApp("codebook_browser"))
# })
#
# # recordTest("tests/testthat/label_browser/")
#
# test_that("codebook browser", {
#   skip_on_cran()
#   expect_pass(testApp("label_browser"))
# })
#
test_that("the interactive browsers know the dataset", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("miniUI")
  skip_if_not_installed("rstudioapi")
  old <- options(shiny.testmode = TRUE)
  on.exit(options(old))
  # is not in the global environment
  my_data <- data.frame(a = 1:3)
  attributes(my_data$a)$label <- "My label"
  for (browser in list(label_browser, codebook_browser)) {
    app <- browser(my_data, viewer = NULL)
    shiny::testServer(app, {
      session$setInputs(data = "my_data")
      expect_identical(reactiveData()$label, "My label")
      session$setInputs(data = "does_not_exist")
      expect_match(output$pending$html, "No dataset named 'does_not_exist'")
    })
  }
})

test_that("the browsers work if there is nothing in the global environment", {
  expect_length(find_dfs_in_environment(new.env(), required = FALSE), 0)
  expect_error(find_dfs_in_environment(new.env()), "No data frames")
  env <- list2env(list(b = data.frame(), a = data.frame(), c = 1))
  expect_setequal(find_dfs_in_environment(env), c("a", "b"))

  skip_if_not_installed("shiny")
  skip_if_not_installed("miniUI")
  skip_if_not_installed("rstudioapi")
  old <- options(shiny.testmode = TRUE)
  global <- as.list(globalenv())
  rm(list = names(global), envir = globalenv())
  on.exit({
    options(old)
    list2env(global, globalenv())
  })
  expect_s3_class(label_browser(codebook::bfi, viewer = NULL), "shiny.appobj")
  expect_s3_class(codebook_browser(codebook::bfi, viewer = NULL), "shiny.appobj")
})
