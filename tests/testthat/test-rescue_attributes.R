test_that("attributes can be rescued", {
  bfi <- data.frame(matrix(data = rnorm(300), ncol = 3))
  names(bfi) <- c("bfi_e1", "bfi_e2R", "bfi_e3")
  attributes(bfi$bfi_e1)$label <- "I am outgoing."
  attributes(bfi$bfi_e2R)$label <- "I prefer books to people."
  bfi$bfi_e <- rowMeans(bfi[, c("bfi_e1", "bfi_e2R", "bfi_e3")])
  bfi <- detect_scales(bfi, quiet = TRUE) # create attributes
  bfi_no_labels <- zap_attributes(bfi, "label")
  expect_equivalent(bfi_no_labels, bfi)
  expect_failure(expect_identical(bfi_no_labels, bfi))
  bfi_with_labels <- rescue_attributes(bfi_no_labels, bfi)
  expect_identical(bfi_with_labels, bfi)
})

test_that("incompatible attributes are not rescued", {
  with <- data.frame(x = factor(c("a", "b")))
  attributes(with$x)$label <- "Item"
  without <- data.frame(x = c("a", "b"), stringsAsFactors = FALSE)
  expect_silent(rescued <- rescue_attributes(without, with))
  expect_identical(attributes(rescued$x), list(label = "Item"))
  expect_true(is.character(rescued$x))

  # integer codes can be turned back into a factor
  codes <- data.frame(x = 1:2)
  expect_identical(rescue_attributes(codes, with), with)
})

test_that("attributes can be rescued if numbers changed their type", {
  # e.g. after reading a CSV file
  with <- data.frame(factor = factor(c("a", "b", NA)),
                     labelled = haven::labelled(c(1, 2, NA), c(yes = 1)),
                     integer = haven::labelled(c(1L, 2L, NA), c(yes = 1L)),
                     empty = haven::labelled(rep(NA_real_, 3), c(yes = 1)))
  without <- data.frame(factor = c(1, 2, NA), labelled = c(1L, 2L, NA),
                        integer = c(1, 2, NA), empty = NA)
  expect_silent(rescued <- rescue_attributes(without, with))
  expect_identical(rescued, with)

  # values are never changed
  without <- data.frame(factor = c(1, 9, NA), integer = c(1.5, 2, NA))
  expect_silent(rescued <- rescue_attributes(without, with))
  expect_identical(rescued$factor, c(1, 9, NA))
  expect_identical(typeof(rescued$integer), "double")
  expect_false(haven::is.labelled(rescued$integer))
  expect_identical(attributes(rescued$integer)$labels, c(yes = 1L))
})

test_that("64-bit integers are not corrupted", {
  # they are stored in doubles, but not as the same number
  original <- structure(c(4.9e-324, 9.9e-324), class = "integer64", label = "Big")
  rescued <- rescue_attributes(data.frame(x = 1:2), data.frame(x = original))
  expect_equivalent(rescued$x, c(1, 2))
  expect_identical(attributes(rescued$x), list(label = "Big"))
})
