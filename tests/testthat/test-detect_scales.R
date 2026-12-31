
test_that("related items of form scale_1r are detected", {
  bfi <- data.frame(matrix(data = rnorm(500), ncol = 5))
  names(bfi) <- c("bfi_e1", "bfi_e2R", "bfi_e3", "bfi_n1", "bfi_n2")
  bfi$bfi_e <- rowMeans(bfi[, c("bfi_e1", "bfi_e2R", "bfi_e3")])
  expect_warning(
    expect_message(bfi <- detect_scales(bfi), "bfi_e items"),
    "bfi_n items found, but")
  expect_equal(attributes(bfi$bfi_e)$scale_item_names,
               c("bfi_e1", "bfi_e2R", "bfi_e3"))
  expect_match(attributes(bfi$bfi_e)$label, "3 bfi_e items")
  expect_equal(attributes(bfi$bfi_n1)$scale_item_names, NULL)
  expect_equal(attributes(bfi$bfi_n1)$label, NULL)

  # scales that aren't aggregates of the items we detect are warned about
  bfi$bfi_e <- rowMeans(bfi[, c("bfi_e1", "bfi_e2R", "bfi_n1")])
  expect_warning(detect_scales(bfi, TRUE), "not perfectly correlated")
})



test_that("related items of form scale_1r are detected", {
  bfi <- data.frame(matrix(data = rnorm(500), ncol = 5))
  names(bfi) <- c("bfi_e1", "bfi_e2R", "bfi_e3", "bfi_n1", "bfi_n2")
  bfi$bfi_e <- rowMeans(bfi[, c("bfi_e1", "bfi_e2R", "bfi_e3")])
  expect_warning(
    expect_message(bfi <- detect_scales(bfi), "bfi_e items"),
    "bfi_n items found, but")
  expect_equal(attributes(bfi$bfi_e)$scale_item_names,
               c("bfi_e1", "bfi_e2R", "bfi_e3"))
  expect_match(attributes(bfi$bfi_e)$label, "3 bfi_e items")
  expect_equal(attributes(bfi$bfi_n1)$scale_item_names, NULL)
  expect_equal(attributes(bfi$bfi_n1)$label, NULL)

  # scales that aren't aggregates of the items we detect are warned about
  bfi$bfi_e <- rowMeans(bfi[, c("bfi_e1", "bfi_e2R", "bfi_n1")])
  expect_warning(detect_scales(bfi, TRUE), "not perfectly correlated")
})


test_that("attributes can be zapped", {
  bfi <- data.frame(matrix(data = rnorm(300), ncol = 3))
  names(bfi) <- c("bfi_e1", "bfi_e2R", "bfi_e3")
  attributes(bfi$bfi_e1)$label <- "I am outgoing."
  attributes(bfi$bfi_e2R)$label <- "I prefer books to people."
  attributes(bfi$bfi_e3)$label <- "I love to party."
  bfi$bfi_e <- rowMeans(bfi[, c("bfi_e1", "bfi_e2R", "bfi_e3")])
  bfi <- detect_scales(bfi, quiet = TRUE) # create attributes
  bfi <- zap_attributes(bfi, "label")
  expect_null(attributes(bfi$bfi_e)$label)
  expect_null(attributes(bfi$bfi_e1)$label)
  expect_null(attributes(bfi$bfi_e2R)$label)
  expect_null(attributes(bfi$bfi_e3)$label)
  expect_match(attributes(bfi$bfi_e)$scale_item_names, "bfi_e")
  bfi$bfi_e <- zap_attributes(bfi$bfi_e)
  expect_null(attributes(bfi$bfi_e3)$scale_item_names)
})



test_that("variables that look like scales, but aren't, don't cause errors", {
  # a single item
  x <- data.frame(age = 1:5, age_2 = 2:6)
  expect_silent(expect_identical(detect_scales(x), x))
  # not numeric
  x <- data.frame(name = letters[1:3], name_1 = letters[1:3],
                  name_2 = letters[1:3])
  expect_warning(expect_identical(detect_scales(x), x), "not numeric")
  # no variance
  x <- data.frame(x = c(1, 1), x_1 = c(1, 1), x_2 = c(1, 1))
  expect_warning(detect_scales(x, quiet = TRUE), "not perfectly correlated")
})

test_that("only the documented attributes are zapped by default", {
  x <- data.frame(
    factor = factor(c("a", "b")),
    date = as.Date(c("2020-01-01", "2020-01-02")),
    labelled = haven::labelled(c(1, 2), c(no = 1, yes = 2), label = "Item"),
    spss = haven::labelled_spss(c(1, 99), c(no = 1), na_values = 99),
    plain = 1:2)
  unlabelled <- x
  attributes(x$factor)$label <- "A factor"
  attributes(x$date)$format.spss <- "DATE11"
  attributes(x$labelled)$item <- list(type = "mc")

  zapped <- zap_attributes(x)
  # used to be turned into numbers
  expect_identical(zapped$factor, unlabelled$factor)
  expect_identical(zapped$date, unlabelled$date)
  expect_identical(attributes(zapped$labelled), list(item = list(type = "mc")))
  expect_identical(zapped$spss, c(1, 99))
  expect_identical(zapped$plain, 1:2)
  expect_identical(zap_attributes(x$factor), unlabelled$factor)
  # the same if they are specified explicitly
  expect_identical(zap_attributes(x, eval(formals(zap_attributes)$attributes)),
                   zapped)

  # but everything can still be zapped
  for (variable in zap_attributes(x, attributes = NULL)) {
    expect_null(attributes(variable))
  }
})
