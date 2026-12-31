context("Test plots")

test_that("plot labelled", {
  data("bfi", package = 'codebook')
  wd <- getwd()
  dir <- tempdir()
  setwd(dir)
  on.exit(setwd(wd))

  # Likert item (numeric, all labelled)
  expect_silent(p <- plot_labelled(bfi$BFIK_open_2))
  expect_silent(print(p))
  expect_s3_class(p, "ggplot")
  expect_identical(p$scales$scales[[1]]$is_discrete(), FALSE)

  # Likert item (numeric, poles labelled)
  open2 <- bfi$BFIK_open_2
  attributes(open2)$labels <- attributes(open2)$labels[c(1,5)]
  expect_silent(p <- plot_labelled(open2))
  expect_silent(print(p))
  expect_s3_class(p, "ggplot")
  expect_identical(p$scales$scales[[1]]$is_discrete(), FALSE)

  # Likert item (numeric, all labelled) vertical
  expect_silent(p <- plot_labelled(bfi$BFIK_open_2,
                                              go_vertical = TRUE))
  expect_silent(print(p))
  expect_s3_class(p, "ggplot")
  expect_identical(p$scales$scales[[1]]$is_discrete(), FALSE)

  # Numeric, many, no labels
  expect_silent(p <- plot_labelled(rnorm(50)))
  expect_silent(print(p))
  expect_s3_class(p, "ggplot")
  expect_identical(p$scales$scales[[1]]$is_discrete(), FALSE)

  # Numeric, many, labelled
  x <- rnorm(50)
  x <- haven::labelled(x, c("lo" = -2, "hi" = 2))
  expect_silent(p <- plot_labelled(x))
  expect_silent(print(p))
  expect_s3_class(p, "ggplot")
  expect_identical(p$scales$scales[[1]]$is_discrete(), FALSE)

  # numeric, few
  expect_silent(p <- plot_labelled(
    zap_attributes(bfi$BFIK_agree_1R)))
  expect_silent(print(p))
  expect_s3_class(p, "ggplot")
  expect_identical(p$scales$scales[[1]]$is_discrete(), FALSE)

  # Likert type scale, continuous values
  expect_silent(p <- plot_labelled(bfi$BFIK_agree))
  expect_silent(print(p))
  expect_s3_class(p, "ggplot")
  expect_identical(p$scales$scales[[1]]$is_discrete(), FALSE)

  # Characters
  expect_silent(p <- plot_labelled(letters))
  expect_silent(print(p))
  expect_s3_class(p, "ggplot")
  expect_identical(p$scales$scales, list())

  # Characters
  ll <- letters[1:3]
  names(ll) <- paste0("letter: ", ll)
  labelled_letters <- haven::labelled(ll, ll)
  expect_silent(p <- plot_labelled(labelled_letters))
  expect_silent(print(p))
  expect_s3_class(p, "ggplot")
  expect_identical(p$scales$scales, list())

  im <- haven::tagged_na("i")
  mm <- haven::tagged_na("m")
  miss <- haven::labelled(c(rep(im, 10), rep(mm,2), 1:3, 2, 2),
                          c("forgot" = im, "skipped" = mm))
  expect_silent(p <- plot_labelled(miss, "miss"))
  expect_silent(print(p))
  expect_identical(p$scales$scales[[1]]$is_discrete(), FALSE)

  miss2 <- miss[is.na(miss)]
  miss3 <- miss[!is.na(miss)]
  attributes(miss3) <- attributes(miss2) <- attributes(miss)
  expect_silent(p <- plot_labelled(miss2, "miss2"))
  expect_silent(print(p))
  expect_identical(p$scales$scales, list())

  expect_silent(p <- plot_labelled(miss3, "miss3"))
  expect_silent(print(p))
  expect_identical(p$scales$scales[[1]]$is_discrete(), FALSE)

  miss4 <- haven::labelled(c(rep(im, 10), rep(mm,2), 1:3),
                          c("forgot" = im, "skipped" = mm,
                            "middle" = 2))
  expect_silent(p <- plot_labelled(miss4, "miss4"))
  expect_silent(print(p))
  expect_identical(p$scales$scales[[1]]$is_discrete(), FALSE)

  miss5 <- haven::labelled(c(rep(im, 10), rep(mm,2), letters[1:3]),
                           c("forgot" = im, "skipped" = mm,
                             "middle" = "b"))
  expect_silent(p <- plot_labelled(miss5))
  expect_silent(print(p))
  expect_identical(p$scales$scales, list())

  unlink(paste0(dir, "/Rplots.pdf"), recursive = TRUE)
})

test_that("likert from items", {
  data("bfi", package = 'codebook')
  library(dplyr)
  items <- bfi %>% select(starts_with("BFIK_consc_"))
  expect_silent(lik <- likert_from_items(items))
  expect_identical(class(lik), c("likert"))
  expect_identical(dim(lik$items), dim(items))
  suppressWarnings(graphics::plot(lik), classes = "lifecycle_warning_deprecated")

  items <- bfi %>% select(starts_with("BFIK_consc_")) %>% zap_attributes()
  expect_silent(lik <- likert_from_items(items))
  expect_identical(class(lik), c("likert"))
  expect_identical(dim(lik$items), dim(items))
})


test_that("unlabelled values are shown properly next to labelled ones (#67)", {
  bars <- function(p) {
    built <- ggplot2::ggplot_build(p)$data[[1]]
    built <- built[built$count > 0, ]
    stats::setNames(built$count, round(built$x, 2))
  }
  breaks <- function(p) { p$scales$scales[[1]]$breaks }

  x <- haven::labelled(c(rep(0, 9), rep(1, 8), 3, NA, NA),
                       c(Refused = -9, `Dont know` = -8))
  expected <- c("0" = 9, "1" = 8, "3" = 1)
  expect_silent(p <- plot_labelled(x))
  expect_equal(bars(p), expected)
  expect_equivalent(sort(breaks(p)), c(-9, -8, 0, 1, 3))
  # missing values made a difference
  expect_equal(bars(plot_labelled(x[!is.na(x)])), expected)

  # as many labels as values, but not for these values
  x <- haven::labelled(c(0, 1, 1), c(Refused = -9, `Dont know` = -8))
  expect_equivalent(sort(breaks(plot_labelled(x))), c(-9, -8, 0, 1))

  # user-defined missing values
  x <- haven::labelled_spss(c(1, 2, 3, 99), c(low = 1, refused = 99),
                            na_values = 99)
  p <- plot_labelled(x)
  expect_equal(bars(p), c("1" = 1, "2" = 1, "3" = 1))
  expect_false(99 %in% breaks(p))
})

test_that("bars are wide enough to be visible", {
  geom <- function(x) { class(plot_labelled(x)$layers[[1]]$stat)[1] }
  expect_identical(geom(c(1, 2, 2, 5)), "StatCount")
  expect_identical(geom(c(1, 1.0001, 5)), "StatBin")
  expect_identical(geom(mtcars$mpg), "StatBin")
})

test_that("likert items share the same, ordered levels", {
  # order of appearance used to determine the order
  items <- data.frame(a = c(3, 5, 1, 2, 4), b = c(5, 5, 1, 2, 4),
                      c = c(2, 2, 2, 2, 1))
  lik <- likert_from_items(items)
  for (item in lik$items) {
    expect_identical(levels(item), as.character(1:5))
  }
  expect_equivalent(as.numeric(as.character(lik$items$a)), items$a)

  # only the poles are labelled, not all values occur
  poles <- function(x) { haven::labelled(x, c(low = 1, high = 5)) }
  lik <- likert_from_items(data.frame(a = poles(1:5 + 0),
                                      b = poles(c(1, 1, 2, 5, 5)),
                                      c = poles(c(3, 3, 3, 3, 3))))
  for (item in lik$items) {
    expect_identical(levels(item), c("low", "2", "3", "4", "high"))
  }

  # user-defined missing values aren't a response option
  lik <- likert_from_items(data.frame(a = haven::labelled_spss(
    c(1, 2, 3, 99), c(low = 1, high = 3, refused = 99), na_values = 99)))
  expect_identical(levels(lik$items[[1]]), c("low", "2", "high"))

  # factors keep their order
  lik <- likert_from_items(data.frame(
    a = factor(c("no", "yes"), levels = c("no", "maybe", "yes")),
    b = factor(c("yes", "yes"), levels = c("no", "maybe", "yes"))))
  expect_identical(levels(lik$items[[2]]), c("no", "maybe", "yes"))
})

test_that("infinite values can be plotted", {
  for (x in list(log(c(0, 1, 0, 1)), c(-Inf, 1, Inf), log(0:10), c(Inf, -Inf),
                 c(Inf, Inf), haven::labelled(c(-Inf, 0), c(zero = 1)),
                 c(-1500000000L, 5L, 1500000000L))) {
    grDevices::pdf(NULL)
    expect_error(suppressWarnings(print(plot_labelled(x, "x"))), NA)
    grDevices::dev.off()
  }
})

test_that("missing values without labels can be plotted", {
  a <- haven::tagged_na("a")
  x_values <- function(p) {
    unique(as.character(rlang::eval_tidy(p$mapping$x)))
  }
  # no labels at all or only for valid values
  expect_silent(p <- plot_labelled(haven::labelled(c(a, NA, a)), "x"))
  expect_setequal(x_values(p), c("NA(a)", "NA"))
  x <- haven::labelled(c(a, NA), c(low = 1))
  attributes(x)$labels <- attributes(x)$labels[0]
  expect_silent(plot_labelled(x, "x"))
  # characters
  expect_silent(p <- plot_labelled(haven::labelled(c("x", "x", "y")), "x"))
  expect_setequal(x_values(p), c("x", "y"))
})

test_that("likert plots never show missing values", {
  spss <- function(x, ...) { haven::labelled_spss(x, na_values = 99, ...) }
  responses <- function(items) {
    unique(unlist(lapply(likert_from_items(items)$items, levels)))
  }
  # no value labels
  items <- data.frame(a = spss(c(1:5, 3, 99, 99)), b = spss(c(5:1, 1, 99, 99)))
  expect_identical(responses(items), as.character(1:5))
  expect_equal(likert_from_items(items)$results$`3`, c(2, 1) / 6 * 100)
  # with factors
  items <- data.frame(a = factor(c("low", "high", "low"), levels = c("low", "high")),
                      b = spss(c(1, 2, 99), c(low = 1, high = 2, refused = 99)))
  expect_identical(responses(items), c("low", "high"))
})

test_that("likert plots show original responses of reversed items", {
  labels <- c(disagree = 1, neutral = 3, agree = 5)
  item <- function(x) { haven::labelled(x, labels) }
  a <- c(5, 5, 4, 1)
  # everybody responded the same to both
  items <- data.frame(a = item(a), b_R = reverse_labelled_values(item(a)))
  percent <- function(items) {
    results <- likert_from_items(items)$results
    results[order(results$Item), -1]
  }
  expected <- c(25, 0, 0, 25, 50)
  for (order in list(1:2, 2:1)) {
    results <- percent(items[, order])
    expect_identical(names(results), c("disagree", "2", "neutral", "4", "agree"))
    expect_equivalent(unlist(results[1, ]), expected)
    expect_equivalent(unlist(results[2, ]), expected)
  }

  # no labels can be shown, if they don't fit
  items <- data.frame(a = item(a), b = haven::labelled(a, c(never = 1, always = 5)))
  expect_identical(names(percent(items)), as.character(1:5))

  data("bfi", package = "codebook")
  items <- bfi[, attributes(bfi$BFIK_agree)$scale_item_names]
  results <- likert_from_items(items)$results
  agree_2 <- results[grepl("BFIK_agree_2", results$Item, fixed = TRUE), ]
  fully <- grep("^5", names(results))
  expect_equal(agree_2[[fully]], 100 * mean(vctrs::vec_data(bfi$BFIK_agree_2) == 5))
})

test_that("there is no likert plot without different responses", {
  expect_null(likert_from_items(data.frame(a = c(0, 0), b = c(0, 0))))
  expect_null(likert_from_items(data.frame(a = c(NA, NA))))
})

test_that("likert plots don't invent response options", {
  responses <- function(x, labels) {
    items <- data.frame(a = haven::labelled(x, labels),
                        b = haven::labelled(rev(x), labels))
    lapply(likert_from_items(items)$items, levels)[[1]]
  }
  # no answer was not defined as missing, would affect the middle
  scale <- c(a = 1, b = 2, c = 3, d = 4, e = 5, none = 9)
  expect_identical(responses(c(1, 2, 3, 5, 5), scale), names(scale))
  expect_identical(responses(c(1, 2, 3, 5, 9), scale), names(scale))
  scale <- c(never = 0, monthly = 2, weekly = 4, daily = 6)
  expect_identical(responses(c(0, 2, 6, 6), scale), names(scale))
  # but a gap without a label is an option that nobody chose
  expect_identical(responses(c(1, 2, 4, 5), c(low = 1, high = 5)),
                   c("low", "2", "3", "4", "high"))
  expect_identical(responses(c(1, 2, 7), c(low = 1, high = 7)),
                   c("low", 2:6, "high"))
})

test_that("likert plots work if some value labels are empty", {
  labels <- stats::setNames(1:5 + 0, c("disagree", "", "", NA, "agree"))
  item <- function(x) { haven::labelled(x, labels) }
  a <- c(5, 5, 4, 1)
  items <- data.frame(a = item(a), b_R = reverse_labelled_values(item(a)))
  expect_silent(lik <- likert_from_items(items))
  expect_identical(levels(lik$items$a), c("disagree", "2", "3", "4", "agree"))
  expect_equivalent(unlist(lik$results[2, -1]), unlist(lik$results[1, -1]))
})
