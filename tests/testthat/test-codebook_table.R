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

test_that("each value is formatted separately", {
  x <- data.frame(year = c(1987, 2019, 2003), age = c(18.5, 33, 99),
                  tiny = c(.0000123, .5, .9), id = 100000000001:100000000003,
                  none = NA_real_, income = c(0, 1e5, 1e6))
  cb <- codebook_table(x)
  expect_identical(cb$min, c("1987", "18.5", "1.2e-05", "100000000001", NA, "0"))
  expect_identical(cb$median[6], "100000")
  expect_identical(cb$max, c("2019", "99", "0.9", "100000000003", NA, "1000000"))
})

test_that("names of attribute values are neither lost nor mistaken for columns", {
  # as taken from a dictionary
  dictionary <- c(age = "Age in years")
  x <- dplyr::tibble(age = c(20, 30, 40), sex = c(1, 2, 1), single = c(1, 2, -9))
  attributes(x$age)$label <- dictionary["age"]
  # as imported by foreign::read.spss()
  attributes(x$sex)$value.labels <- c(male = "1", female = "2")
  attributes(x$single)$value.labels <- c(refused = "-9")
  attributes(x$single)$codes <- c(first = 1, second = 2)
  # both attributes are named after the variable
  x$scaled <- scale(x[, "age"])
  expect_silent(cb <- codebook_table(x))
  expect_identical(cb$name, names(x))
  expect_identical(cb$label, c("Age in years", NA, NA, NA))
  expect_identical(cb$value_labels, c(NA, "1. male,\n2. female", "-9. refused", NA))
  expect_identical(cb$codes, c(NA, NA, "first = 1, second = 2", NA))
  expect_identical(cb$`scaled:center`, c(NA, NA, NA, "30"))
  expect_false(any(c("age", "male", "refused") %in% names(cb)))
})

test_that("nested attributes fit into one row", {
  x <- data.frame(a = 1:2)
  attributes(x$a)$label <- "A"
  attributes(x$a)$nested <- list(p = 1, q = list(r = 1:2, s = list(t = 3, u = mean)))
  attributes(x$a)$unnamed <- list("x", 1, list(2, 3))
  attributes(x$a)$duplicated <- list(p = 2, p = 3)
  expect_silent(cb <- codebook_table(x))
  expect_identical(nrow(cb), 1L)
  expect_identical(cb$label, "A")
  expect_identical(cb$unnamed, "x, 1, 2, 3")
  expect_identical(cb$r, "1, 2")
  expect_identical(cb$p, "1")

  # response options are used, if there are no value labels
  x <- data.frame(a = c("1", "2"), stringsAsFactors = FALSE)
  attributes(x$a)$item <- list(type = "mc", choices = list(`1` = "yes", `2` = "no"))
  expect_identical(codebook_table(x)$value_labels, "1. yes,\n2. no")
})

test_that("codebook table works for all variables of the Qualtrics example", {
  results <- readRDS(system.file("extdata/ryan.rds", package = "codebook"))
  metadata <- readRDS(system.file("extdata/metadata.rds", package = "codebook"))
  for (i in seq_along(results)) {
    attributes(results[[i]])$item <- metadata$questions[[names(results)[i]]]
  }
  cb <- codebook_table(results)
  expect_identical(cb$name, names(results))
  expect_false(anyNA(cb$label))
})

test_that("unique values of times are shown as a range", {
  x <- data.frame(time = as.difftime(1:12, units = "hours"),
                  date = as.Date("2020-01-01") + 0:11)
  x$tied <- as.difftime(rep(2, 12), units = "mins")
  cb <- codebook_table(x, unique_values = TRUE)
  expect_identical(cb$unique_values,
                   c("1 hours - 12 hours", "2020-01-01 - 2020-01-12", "2 mins"))

  skip_if_not_installed("hms")
  x <- data.frame(time = hms::hms(hours = 1:12))
  expect_identical(codebook_table(x, unique_values = TRUE)$unique_values,
                   "01:00:00 - 12:00:00")
})

test_that("metadata of variables with several parts can be listed", {
  x <- dplyr::tibble(id = 1:3, list = list(1, 2, 3), matrix = cbind(a = 1:3, b = 4:6))
  md <- metadata_list(x[, c("id", "list")], only_existing = FALSE)$variableMeasured
  expect_identical(md[[1]]$value, "Number")
  expect_null(md[[2]]$value)
  md <- metadata_list(x["matrix"], only_existing = FALSE)$variableMeasured
  expect_equal(nrow(md[[1]]$data_summary), 2)
})
