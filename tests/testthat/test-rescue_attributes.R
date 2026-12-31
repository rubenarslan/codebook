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
