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
