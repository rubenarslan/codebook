context("Test plots")

test_that("codebook skim", {
  data("bfi", package = 'codebook')
  bfi$number <- 1:nrow(bfi)
  bfi$alltrue <- T
  bfi$factor <- factor(1:nrow(bfi) > 10)

  expect_silent(skim_codebook(bfi))
})


test_that("codebook skim", {
  data("bfi", package = 'codebook')
  bfi$number <- 1:nrow(bfi)
  bfi$alltrue <- T
  bfi$factor <- factor(1:nrow(bfi) > 10)

  testthat::expect_silent(skimmed <- skim_codebook(bfi))
  testthat::expect_silent(skimmed_part <- skimr::partition(skimmed))
  testthat::expect_silent(skimmed_part <-
                            coerce_skimmed_summary_to_character(skimmed_part))
  skimmed_part %>% purrr::map(~ dplyr::summarise_all(., typeof)) %>%
    dplyr::bind_rows(.id = "type")
})

test_that("wide codebook skim", {
  data("bfi", package = 'codebook')
  bfi$number <- 1:nrow(bfi)
  bfi$alltrue <- T
  bfi$factor <- factor(1:nrow(bfi) > 10)

  testthat::expect_silent(skimmed <- skim_to_wide_labelled(bfi))
})

test_that("codebook table", {
  data("bfi", package = 'codebook')
  bfi$number <- 1:nrow(bfi)
  bfi$alltrue <- T
  bfi$factor <- factor(1:nrow(bfi) > 10)

  testthat::expect_silent(cb_table <- codebook_table(bfi))
  testthat::expect_equal(nrow(cb_table), ncol(bfi))
  testthat::expect_equal(cb_table$name, colnames(bfi))
  testthat::expect_equal(typeof(cb_table$min), "character")
  testthat::expect_equal(typeof(cb_table$mean), "double")
})


test_that("codebook table generation", {
  data("bfi", package = 'codebook')
  library(dplyr)
  bfi <- bfi %>% select(-starts_with("BFIK_extra"),
                        -starts_with("BFIK_agree"),
                        -starts_with("BFIK_open"))
  bfi$age <- 1:nrow(bfi)
  bfi$labelled_char <- haven::labelled(letters[1:nrow(bfi)], label = "Letters",
                                      labels = c("A" = "a", "B" = "b"))
  expect_silent(cb <- codebook_table(bfi))
  expect_identical(names(cb),
                   c("name", "label", "type", "type_options", "data_type",
                     "value_labels", "optional", "scale_item_names",
                     "item_order", "n_missing", "complete_rate",
                     "n_unique", "empty", "count", "min", "median", "max",
                     "mean", "sd", "whitespace", "n_value_labels", "hist"))
  expect_equal(nrow(cb), ncol(bfi))
  expect_identical(cb$name, names(bfi))
})

test_that("codebook table generation, no attributes", {
  data("bfi", package = 'codebook')
  library(dplyr)
  bfi <- bfi %>% select(-starts_with("BFIK_extra"),
                        -starts_with("BFIK_agree"),
                        -starts_with("BFIK_open"))
  bfi <- bfi %>% head() %>% zap_attributes(attributes = NULL)
  # drops attributes
  bfi$age <- 1:nrow(bfi)
  expect_silent(cb <- codebook_table(bfi))
  expect_identical(names(cb),
                   c("name", "data_type", "n_missing", "complete_rate",
                     "n_unique", "empty", "count", "min", "median", "max",
                     "mean", "sd", "whitespace", "hist", "label"))
  expect_equal(nrow(cb), ncol(bfi))
  expect_identical(cb$name, names(bfi))
})


test_that("codebook table copes with attributes that are not single values", {
  x <- data.frame(id = 1:3)
  x$scaled <- scale(x$id)
  x$ts <- ts(1:3)
  x$named <- c(a = 1, b = 2, c = 3)
  x$contrasts <- factor(c("a", "b", "c"))
  contrasts(x$contrasts) <- contr.sum(3)
  x$vector <- structure(1:3, codes = c(8, 9))
  x$fun <- structure(1:3, fun = mean, env = globalenv(), empty = character(0))
  expect_silent(cb <- codebook_table(x))
  expect_identical(cb$name, names(x))
  expect_identical(cb$data_type[2:4], rep("numeric", 3))
  expect_identical(cb$codes[6], "8, 9")
  expect_false(any(c("contrasts", "fun", "env", "empty") %in% names(cb)))
})

test_that("codebook table ignores groups", {
  x <- dplyr::group_by(data.frame(g = c(1, 1, 2), x = 1:3), g)
  expect_silent(cb <- codebook_table(x))
  expect_identical(cb$name, c("g", "x"))
  expect_equal(cb$mean[2], 2)
})

test_that("codebook table can list unique values", {
  x <- data.frame(geo = c("GBR", "DEU", "FRA", "GBR"), value = c(1, 2, 3, NA))
  x$sex <- haven::labelled(c(2, 1, 1, NA), c(m = 1, f = 2))
  x$missing <- NA
  expect_false("unique_values" %in% names(codebook_table(x)))
  expect_identical(codebook_table(x, unique_values = TRUE)$unique_values,
                   c("DEU, FRA, GBR", "1 - 3", "1, 2", NA))
  expect_identical(codebook_table(x, unique_values = TRUE,
                                  max_unique_values = 2)$unique_values[1],
                   "DEU, FRA, [...]")
})

test_that("only valid labels define the range in the metadata", {
  x <- data.frame(
    only_missing = haven::labelled(c(1, haven::tagged_na("a")),
                                   c(refused = haven::tagged_na("a"))),
    spss = haven::labelled_spss(c(1, 99), c(low = 1, high = 5, refused = 99),
                                na_values = 99))
  expect_silent(md <- metadata_list(x)$variableMeasured)
  expect_null(md[[1]]$maxValue)
  expect_equal(md[[2]]$maxValue, 5)
})
