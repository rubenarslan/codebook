context("Reliability computation")


test_that("Internal consistencies can be computed with psych", {
  skip_if_not_installed("psych")

  data("bfi", package = "codebook")
  library(dplyr)
  bfi <- bfi %>% select(-starts_with("BFIK_extra"),
                        -starts_with("BFIK_neuro"),
                        -starts_with("BFIK_open"))

  rels <- compute_reliabilities(bfi, use_psych = TRUE)
  expect_equal(length(rels), 2)
  expect_equal(length(rels$BFIK_agree), 1)
  expect_identical(names(rels$BFIK_agree), "internal_consistency")
  agree_output <- rels$BFIK_agree$internal_consistency
  open_output <- rels$BFIK_open$internal_consistency
  expect_equal(round(
    agree_output$total$raw_alpha,3),
    0.801)
  expect_equal(codebook:::pull_reliability(rels$BFIK_agree),
               "Cronbach's α [95% CI] = 0.8 [0.68;0.92]")
})

test_that("Retest reliabilities can be computed", {
  skip_if_not_installed("psych")
  data("bfi", package = "codebook")
  library(dplyr)
  bfi <- bfi %>% select(-starts_with("BFIK_extra"),
                        -starts_with("BFIK_neuro"),
                        -starts_with("BFIK_open"),
                        -starts_with("BFIK_consc"))
  expect_silent(bfi2 <- bind_rows(bfi, bfi %>%
                          mutate(created = created + 1e7)))
  bfi2 <- rescue_attributes(bfi2, bfi)
  expect_silent(rels <- compute_reliabilities(bfi2,
                                              survey_repetition = "repeated_once"))
  expect_equal(length(rels), 1)
  expect_equal(length(rels$BFIK_agree), 3)
  expect_identical(names(rels$BFIK_agree), c("internal_consistency_T1",
                                             "internal_consistency_T2",
                                             "retest_reliability"))
  expect_equal(codebook:::pull_reliability(rels$BFIK_agree),
               "See details tab")

  agree_output <- rels$BFIK_agree$internal_consistency_T1
  expect_equal(round(agree_output$total$raw_alpha, 3), 0.801)
  agree_output <- rels$BFIK_agree$retest_reliability
  expect_equivalent(round(agree_output$estimate,3), 1)
})


test_that("Multilevel reliabilities can be computed", {
  skip_if_not_installed("psych")
  data("bfi", package = "codebook")
  library(dplyr)
  bfi <- bfi %>% select(-starts_with("BFIK_extra"),
                        -starts_with("BFIK_neuro"),
                        -starts_with("BFIK_consc"))
  fuzz <- function(x) { x + rnorm(length(x)) }
  expect_silent(bfi3 <- bind_rows(bfi,
           bfi %>% mutate(created = created + 86400),
           bfi %>% mutate(created = created + 86400 * 2),
           bfi %>% mutate(created = created + 86400 * 3),
           bfi %>% mutate(created = created + 86400 * 4),
           bfi %>% mutate(created = created + 86400 * 5)
  ) %>% mutate_at(vars(dplyr::matches("_\\d")), fuzz))
  bfi3 <- rescue_attributes(bfi3, bfi)
  expect_warning(rels <- compute_reliabilities(bfi3,
                                  survey_repetition = "repeated_many"))

  expect_equal(length(rels), 2)
  expect_equal(length(rels$BFIK_agree), 1)
  expect_identical(names(rels$BFIK_agree), "multilevel_reliability")
  expect_equal(codebook:::pull_reliability(rels$BFIK_agree),
               "See details tab")

  expect_equal(round(rels$BFIK_agree$multilevel_reliability$Rcn,3), 0)
})


test_that("Retest reliabilities compare the same person", {
  skip_if_not_installed("psych")
  set.seed(1)
  n <- 50
  trait <- rnorm(n)
  occasion <- function(session, created) {
    items <- replicate(3, trait[session] + rnorm(length(session), sd = 0.5))
    x <- data.frame(session = session, created = as.POSIXct(created, tz = "UTC"),
                    s_1 = items[, 1], s_2 = items[, 2], s_3 = items[, 3])
    x$s <- rowMeans(items)
    x
  }
  t1 <- occasion(1:n, "2020-01-01")
  t2 <- occasion(sample(1:n), "2020-02-01")
  retest <- function(x) {
    x <- detect_scales(x, quiet = TRUE)
    compute_reliabilities(x, "repeated_once")$s$retest_reliability$estimate
  }
  expected <- cor(t1$s, t2$s[match(t1$session, t2$session)])
  expect_equivalent(retest(rbind(t1, t2)), expected)
  # rows are not ordered by time
  expect_equivalent(retest(rbind(t2, t1)), expected)
  expect_equivalent(retest(dplyr::as_tibble(rbind(t1, t2))), expected)

  # some responded only once
  some <- t2[t2$session <= 40, ]
  expect_equivalent(retest(rbind(t1, some)),
                    cor(t1$s[1:40], some$s[match(1:40, some$session)]))
})

test_that("Only finished rows count for retest reliabilities", {
  skip_if_not_installed("psych")
  set.seed(1)
  users <- letters[1:20]
  trait <- stats::setNames(rnorm(20), users)
  answer <- function(session) {
    replicate(3, trait[session] + rnorm(length(session), sd = 0.4))
  }
  occasion <- function(session, day, items, finished = TRUE) {
    created <- as.POSIXct("2020-01-01", tz = "UTC") + day * 86400
    ended <- rep(created + 60, length.out = length(session))
    ended[!finished] <- NA
    data.frame(session = session, created = created, ended = ended,
               s_1 = items[, 1], s_2 = items[, 2], s_3 = items[, 3])
  }
  first <- occasion(users, 1, answer(users))
  second <- occasion(users, 9, answer(users))
  # started, but only finished on another day
  abandoned <- occasion(c("a", "b"), c(0, 5), matrix(c(9, -9, 9, -9, NA, NA), 2))
  abandoned$ended <- as.POSIXct(NA)
  unidentified <- occasion(c(NA, NA), c(1, 2), matrix(c(-20, 20), 2, 3))

  retest <- function(x) {
    x$s <- rowMeans(x[, c("s_1", "s_2", "s_3")])
    x <- detect_scales(x, quiet = TRUE)
    compute_reliabilities(x, "repeated_once")$s$retest_reliability
  }
  expected <- cor(rowMeans(first[, 4:6]), rowMeans(second[, 4:6]))
  expect_equivalent(retest(rbind(first, second))$estimate, expected)
  expect_warning(result <- retest(rbind(first, second, abandoned, unidentified)),
                 NA)
  expect_equivalent(result$estimate, expected)
  expect_equivalent(result$parameter, 18)

  # the end was not recorded
  unknown <- rbind(first, second)
  unknown$ended <- NA
  expect_equivalent(retest(unknown)$estimate, expected)

  third <- occasion(users, 20, answer(rev(users)))
  expect_warning(result <- retest(rbind(first, second, third)), "more than twice")
  expect_equivalent(result$estimate, expected)
})
