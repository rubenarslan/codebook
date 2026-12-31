context("detect_missing")

haven_version = as.numeric(
  paste0(unlist(packageVersion("haven")), collapse = ""))

test_that("user-defined missing values read as normal missing by default", {
  num <- haven::read_spss(test_path("different-missings.sav"))
  expect_false(is.na(attributes(num$val1)$labels[1]))
  expect_identical(vctrs::vec_data(num[2, 1][[1]]), NA_real_)
  expect_identical(vctrs::vec_data(num[3, 1][[1]]), NA_real_)
  expect_identical(vctrs::vec_data(num[5, 1][[1]]), NA_real_)

  expect_equal(vctrs::vec_data(num[2, 2][[1]]), 99)
  expect_identical(vctrs::vec_data(num[3, 2][[1]]), NA_real_)
  expect_equal(vctrs::vec_data(num[5, 2][[1]]), 999)

  expect_identical(vctrs::vec_data(num[2, 3][[1]]), NA_real_)
  expect_identical(vctrs::vec_data(num[3, 3][[1]]), NA_real_)
  expect_identical(vctrs::vec_data(num[5, 3][[1]]), NA_real_)

  expect_equal(vctrs::vec_data(num[2, 4][[1]]), 99)
  expect_identical(vctrs::vec_data(num[3, 4][[1]]), NA_real_)
  expect_equal(vctrs::vec_data(num[5, 4][[1]]), 999)

  expect_silent(num <- detect_missing(num))

  expect_identical(vctrs::vec_data(num[6, 1][[1]]), NA_real_)

  expect_true(is.na(attributes(num$val1)$labels[1]))

  expect_identical(vctrs::vec_data(num[2, 4][[1]]), NA_real_)
  expect_identical(vctrs::vec_data(num[3, 4][[1]]), NA_real_)
  expect_identical(vctrs::vec_data(num[5, 4][[1]]), NA_real_)

  expect_equal(vctrs::vec_data(num[2, 2][[1]]), 99)
  expect_identical(vctrs::vec_data(num[3, 2][[1]]), NA_real_)
  expect_equal(vctrs::vec_data(num[5, 2][[1]]), 999)

  expect_silent(num <- detect_missing(num, only_labelled = FALSE))
  expect_equal(sum(num$val1, na.rm = TRUE), 19)
  expect_equal(sum(num$val2, na.rm = TRUE), 19)
  expect_equal(sum(num$val3, na.rm = TRUE), 19)
  expect_equal(sum(num$val4, na.rm = TRUE), 19)

  expect_equal(num[3, 2][[1]][[1]], NA_real_)
  expect_equal(num[5, 2][[1]][[1]], NA_real_)

  attributes(num[, 3][[1]])$na_values <- NULL
  attributes(num[, 3][[1]])$label <- ""
  attributes(num[, 4][[1]])$label <- ""

  expect_identical(num[, 3][[1]], num[, 4][[1]])
})

test_that("labelled_spss can be transformed into more useful tagged na", {
  num <- haven::read_spss(test_path("different-missings.sav"), user_na = TRUE)
  attributes(num[, 3][[1]])$na_values <- NULL
  attributes(num[, 3][[1]])$label <- ""
  attributes(num[, 4][[1]])$label <- ""

  expect_failure(expect_identical(num[, 3][[1]], num[, 4][[1]]))

  if(haven_version > 231) {
  expect_silent(num <- detect_missing(num,
                                      negative_values_are_missing = FALSE,
                                      only_labelled = FALSE))
  expect_equal(sum(num$val1, na.rm = TRUE), 18)
  expect_equal(sum(num$val2, na.rm = TRUE), 18)
  expect_equal(sum(num$val3, na.rm = TRUE), 18)
  expect_equal(sum(num$val4, na.rm = TRUE), 18)


  expect_identical(num[, 3][[1]], num[, 4][[1]])
  expect_equivalent(num[, 1][[1]], num[, 3][[1]])
  expect_equivalent(haven::zap_labels(num[, 1][[1]]), num[, 2][[1]])
  expect_equivalent(num[, 1][[1]], num[, 4][[1]])
  expect_equivalent(num[, 3][[1]], num[, 4][[1]])
  expect_equal(num[3, 2][[1]][[1]], NA_real_)
  expect_equal(num[5, 2][[1]][[1]], NA_real_)

  expect_identical(haven::na_tag(num[, 1][[1]]),
                   c(NA, "a", NA, NA, "b", NA, NA, NA, NA, NA, NA, NA))
  expect_identical(haven::na_tag(num[, 1][[1]]), haven::na_tag(num[, 2][[1]]) )
  expect_identical(haven::na_tag(num[, 1][[1]]), haven::na_tag(num[, 3][[1]]) )
  expect_identical(haven::na_tag(num[, 1][[1]]), haven::na_tag(num[, 4][[1]]) )

  num <- detect_missing(num, negative_values_are_missing = TRUE,
                        only_labelled = FALSE)
  expect_equal(sum(num$val1, na.rm = TRUE), 19)
  expect_equal(sum(num$val2, na.rm = TRUE), 19)
  expect_equal(sum(num$val3, na.rm = TRUE), 19)
  expect_equal(sum(num$val4, na.rm = TRUE), 19)

  expect_identical(haven::na_tag(num[, 1][[1]]),
                   c(NA, "a", NA, NA, "b", "c", NA, NA, NA, NA, NA, NA))
  expect_identical(haven::na_tag(num[, 1][[1]]), haven::na_tag(num[, 2][[1]]) )
  expect_identical(haven::na_tag(num[, 1][[1]]), haven::na_tag(num[, 3][[1]]) )
  expect_identical(haven::na_tag(num[, 1][[1]]), haven::na_tag(num[, 4][[1]]) )
  }
})

test_that("we can also keep labelled_spss", {
  num <- haven::read_spss(test_path("different-missings.sav"), user_na = TRUE)
  attributes(num[, 3][[1]])$na_values <- NULL
  attributes(num[, 3][[1]])$label <- ""
  attributes(num[, 4][[1]])$label <- ""

  expect_failure(expect_identical(num[, 3][[1]], num[, 4][[1]]))

  num <- detect_missing(num, negative_values_are_missing = FALSE,
                        only_labelled = FALSE,
                        use_labelled_spss = TRUE)
  expect_failure(expect_equal(base::sum(num$val1, na.rm = TRUE), 18))
  # SPSS missing values suck because base R does not know them
  sum <- function(x, na.rm = TRUE) { base::sum(x[!is.na(x)]) }
  expect_equal(sum(num$val1, na.rm = TRUE), 18)
  expect_equal(sum(num$val2, na.rm = TRUE), 18)
  expect_equal(sum(num$val3, na.rm = TRUE), 18)
  expect_equal(sum(num$val4, na.rm = TRUE), 18)

  expect_identical(num[, 3][[1]], num[, 4][[1]])
  expect_equivalent(num[, 1][[1]], num[, 3][[1]])
  expect_equivalent(haven::zap_labels(num[, 1][[1]]),
                    haven::zap_labels(num[, 2][[1]]))
  expect_equivalent(num[, 1][[1]], num[, 4][[1]])
  expect_equivalent(num[, 3][[1]], num[, 4][[1]])
  expect_equal(unclass(num[3, 2][[1]])[[1]], NA_real_)
  expect_equal(unclass(num[5, 2][[1]])[[1]], 999)

  if(haven_version > 231) {
    num <- detect_missing(num, negative_values_are_missing = TRUE,
                        only_labelled = FALSE)
    expect_failure(expect_equal(base::sum(num$val1, na.rm = TRUE), 18))

    expect_equal(sum(num$val1, na.rm = TRUE), 19)
    expect_equal(sum(num$val2, na.rm = TRUE), 19)
    expect_equal(sum(num$val3, na.rm = TRUE), 19)
    expect_equal(sum(num$val4, na.rm = TRUE), 19)

    expect_identical(haven::na_tag(num[, 1][[1]]),
                   c(NA, "b", NA, NA, "c", "a", NA, NA, NA, NA, NA, NA))
    expect_identical(haven::na_tag(num[, 1][[1]]), haven::na_tag(num[, 2][[1]]) )
    expect_identical(haven::na_tag(num[, 1][[1]]), haven::na_tag(num[, 3][[1]]) )
    expect_identical(haven::na_tag(num[, 1][[1]]), haven::na_tag(num[, 4][[1]]) )
  }
})


test_that("don't accidentally zap variable labels", {
  data("bfi", package = "codebook")
  bfi$shouldkeep <- haven::labelled(
    c(0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1,
                                0, 0, 0, 0, 0, 0, 0, NA, NA, NA, 0, NA),
                              label = "Test labelled",
                              labels = c(keep = 0, drop = 1))
  labels <- var_label(bfi)
  bfi2 <- detect_missing(bfi, use_labelled_spss = FALSE, vars = "shouldkeep")
  expect_identical(labels, var_label(bfi2))
  expect_identical(attributes(bfi$shouldkeep), attributes(bfi2$shouldkeep))

  bfi2 <- detect_missing(bfi, use_labelled_spss = FALSE)
  expect_identical(labels, var_label(bfi2))
  expect_identical(attributes(bfi$shouldkeep), attributes(bfi2$shouldkeep))
  expect_identical(attributes(bfi$BFIK_open_2)$labels,
                   attributes(bfi2$BFIK_open_2)$labels)
  expect_identical(attributes(bfi$BFIK_open_2)$label,
                   attributes(bfi2$BFIK_open_2)$label)
  expect_identical(attributes(bfi$BFIK_open_2)$class,
                   attributes(bfi2$BFIK_open_2)$class)
  expect_identical(attributes(bfi$BFIK_open_2)$item,
                   attributes(bfi2$BFIK_open_2)$item)
  expect_warning(
    expect_setequal(attributes(bfi$BFIK_open_2), attributes(bfi2$BFIK_open_2))
  )
  expect_identical(bfi, bfi2)
  bfi2 <- detect_missing(bfi, negative_values_are_missing = TRUE)
  expect_identical(labels, var_label(bfi2))
  bfi2 <- detect_missing(bfi, negative_values_are_missing = FALSE,
                         only_labelled = FALSE)
  expect_identical(labels, var_label(bfi2))
  bfi2 <- detect_missing(bfi, negative_values_are_missing = FALSE,
                         learn_from_labels = FALSE,
                         missing = 0, use_labelled_spss = TRUE)
  expect_identical(labels, var_label(bfi2))
  bfi2 <- detect_missing(bfi, use_labelled_spss = TRUE)
  expect_identical(labels, var_label(bfi2))
  expect_failure(expect_identical(bfi, bfi2))
})


test_that("user-defined missing values work even without haven_labelled", {
  num <- rio::import(test_path("different-missings.sav"))
  expect_identical(vctrs::vec_data(num[2, 1][[1]]), NA_real_)
  expect_identical(vctrs::vec_data(num[3, 1][[1]]), NA_real_)
  expect_identical(vctrs::vec_data(num[5, 1][[1]]), NA_real_)

  expect_equal(vctrs::vec_data(num[2, 2][[1]]), 99)
  expect_identical(vctrs::vec_data(num[3, 2][[1]]), NA_real_)
  expect_equal(vctrs::vec_data(num[5, 2][[1]]), 999)

  expect_identical(vctrs::vec_data(num[2, 3][[1]]), NA_real_)
  expect_identical(vctrs::vec_data(num[3, 3][[1]]), NA_real_)
  expect_identical(vctrs::vec_data(num[5, 3][[1]]), NA_real_)

  expect_equal(vctrs::vec_data(num[2, 4][[1]]), 99)
  expect_identical(vctrs::vec_data(num[3, 4][[1]]), NA_real_)
  expect_equal(vctrs::vec_data(num[5, 4][[1]]), 999)

  expect_silent(num <- detect_missing(num))

  expect_identical(vctrs::vec_data(num[2, 4][[1]]), NA_real_)
  expect_identical(vctrs::vec_data(num[3, 4][[1]]), NA_real_)
  expect_identical(vctrs::vec_data(num[5, 4][[1]]), NA_real_)

  expect_equal(vctrs::vec_data(num[2, 2][[1]]), 99)
  expect_identical(vctrs::vec_data(num[3, 2][[1]]), NA_real_)
  expect_equal(vctrs::vec_data(num[5, 2][[1]]), 999)

  expect_silent(num <- detect_missing(num, only_labelled = FALSE))
  expect_equal(sum(num$val1, na.rm = TRUE), 19)
  expect_equal(sum(num$val2, na.rm = TRUE), 19)
  expect_equal(sum(num$val3, na.rm = TRUE), 19)
  expect_equal(sum(num$val4, na.rm = TRUE), 19)

  expect_equal(num[3, 2][[1]][[1]], NA_real_)
  expect_equal(num[5, 2][[1]][[1]], NA_real_)

  attributes(num[, 3][[1]])$na_values <- NULL
  attributes(num[, 3][[1]])$label <- ""
  attributes(num[, 4][[1]])$label <- ""

  expect_identical(num[, 3][[1]], num[, 4][[1]])
})



test_that("can coerce integer to double to label missings", {
  num <- rio::import(test_path("different-missings.sav"))
  old_attr <- attributes(num$val1)
  old_attr$labels <- as.integer(old_attr$labels)
  names(old_attr$labels) <- names(attributes(num$val1)$labels)
  num$val1 <- as.integer(num$val1)
  attributes(num$val1) <- old_attr
  expect_false(is.na(attributes(num$val1)$labels[1]))

  expect_identical(typeof(num$val1), "integer")
  expect_identical(typeof(attributes(num$val1)$labels), "integer")
  expect_identical(vctrs::vec_data(num[2, 1][[1]]), NA_integer_)
  expect_identical(vctrs::vec_data(num[3, 1][[1]]), NA_integer_)
  expect_identical(vctrs::vec_data(num[5, 1][[1]]), NA_integer_)

  expect_warning(num <- detect_missing(num, vars = "val1",
                                       coerce_integer_to_double = FALSE))
  expect_silent(num <- detect_missing(num, vars = "val1",
                                       coerce_integer_to_double = TRUE))
  expect_true(is.na(attributes(num$val1)$labels[1]))

  expect_identical(vctrs::vec_data(num[2, 1][[1]]), NA_real_)
  expect_identical(vctrs::vec_data(num[3, 1][[1]]), NA_real_)
  expect_identical(vctrs::vec_data(num[5, 1][[1]]), NA_real_)
  expect_identical(vctrs::vec_data(num[6, 1][[1]]), NA_real_)
})

test_that("user-defined missing values stay missing", {
  x <- data.frame(x = haven::labelled_spss(
    c(1, 2, 7, 97, -1), c(low = 1, refused = 7, skipped = -1),
    na_values = 7, na_range = c(90, 98), label = "Item"))
  attributes(x$x)$item <- list(type = "mc")
  is_missing <- c(FALSE, FALSE, TRUE, TRUE, TRUE)

  tagged <- detect_missing(x)$x
  expect_identical(is.na(tagged), is_missing)
  expect_identical(haven::is_tagged_na(tagged), is_missing)
  expect_false(inherits(tagged, "haven_labelled_spss"))
  expect_null(attributes(tagged)$na_values)
  expect_identical(names(attributes(tagged)$labels),
                   c("low", "[7] refused", "[-1] skipped"))

  spss <- detect_missing(x, use_labelled_spss = TRUE)$x
  expect_identical(is.na(spss), is_missing)
  expect_equal(vctrs::vec_data(spss), c(1, 2, 7, 97, -1))
  expect_setequal(attributes(spss)$na_values, c(-1, 7))
  expect_equal(attributes(spss)$na_range, c(90, 98))
  # other attributes used to be lost
  expect_identical(attributes(spss)$item, list(type = "mc"))

  not_missing <- detect_missing(x, non_missing = 7)$x
  expect_equal(vctrs::vec_data(not_missing)[3], 7)

  # integers can't be tagged
  x$x <- haven::labelled_spss(c(1L, 7L), c(refused = 7L), na_values = 7L)[
    c(1, 1, 1, 1, 2)]
  expect_warning(untouched <- detect_missing(x), "coerce_integer_to_double")
  expect_identical(untouched, x)
})

test_that("tags that are already used in labels are not used again", {
  x <- data.frame(x = haven::labelled(
    c(1, 2, -1), c(refused = haven::tagged_na("a"), skipped = -1)))
  x <- detect_missing(x)$x
  expect_identical(haven::na_tag(x), c(NA, NA, "b"))
  expect_identical(haven::na_tag(attributes(x)$labels), c("a", "b"))
})

test_that("missing ranges work without value labels", {
  x <- data.frame(age = haven::labelled_spss(c(20, 30, 98), na_range = c(97, 99)))
  expect_silent(spss <- detect_missing(x, use_labelled_spss = TRUE))
  expect_identical(is.na(spss$age), c(FALSE, FALSE, TRUE))
  expect_equal(attributes(spss$age)$na_range, c(97, 99))

  x <- data.frame(age = haven::labelled_spss(c(20, 98, 99), na_values = 98:99 + 0))
  expect_silent(spss <- detect_missing(x, use_labelled_spss = TRUE))
  expect_identical(is.na(spss$age), c(FALSE, TRUE, TRUE))
  expect_false(anyNA(names(attributes(spss$age)$labels)))
})

test_that("labelled codes are kept apart, if there are too many missing codes", {
  x <- data.frame(x = haven::labelled_spss(
    c(1:5, 70:99) + 0, c(low = 1, refused = 99), na_range = c(70, 99)))
  expect_warning(x <- detect_missing(x)$x, "Only 26 can be told apart")
  expect_equal(sum(is.na(x)), 30)
  refused <- haven::na_tag(attributes(x)$labels)[2]
  expect_false(is.na(refused))
  expect_identical(which(haven::na_tag(x) == refused), 35L)
})

test_that("columns that are not plain numbers are ignored", {
  x <- data.frame(x = c(1, 2, 3))
  x$matrix <- cbind(1:3, 4:6) + 0
  x$number <- structure(list(a = 1:3), class = c("not_a_number", "vctrs_rcrd",
                                                 "vctrs_vctr"))
  registerS3method("is.numeric", "not_a_number", function(x) TRUE)
  expect_identical(detect_missing(x["number"]), x["number"])
  expect_identical(detect_missing(x["matrix"]), x["matrix"])

  skip_if_not_installed("lubridate")
  x$period <- lubridate::minutes(1:3)
  x$duration <- lubridate::dminutes(1:3)
  x$interval <- lubridate::interval(as.Date("2020-01-01"), as.Date("2020-01-02"))
  expect_silent(checked <- detect_missing(x, only_labelled = FALSE))
  expect_identical(checked$period, x$period)
  expect_identical(checked$duration, x$duration)
  expect_identical(checked$interval, x$interval)
})
