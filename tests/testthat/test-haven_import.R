context("Files imported via haven")

# haven 2.6.0 replaced attributes such as format.spss with one S7 object (#80)

test_that("codebook table works for SPSS files", {
  sav <- haven::read_sav(system.file("extdata/darktriad.sav",
                                     package = "codebook"))[, 1:6]
  expect_silent(cb <- codebook_table(sav))
  expect_identical(cb$name, names(sav))
  expect_false("haven_meta" %in% names(cb))
  # the same with all versions of haven
  expect_identical(cb$format.spss,
                   c("F8.0", "F8.0", "F8.0", "F8.0", "F3.0", "F1.0"))
  expect_identical(cb$display_width, c(NA, NA, NA, "11", "5", "5"))
})

test_that("codebook table works for Stata and SAS files", {
  dta <- haven::read_dta(system.file("examples/iris.dta", package = "haven"))
  expect_silent(cb <- codebook_table(dta))
  expect_identical(cb$format.stata, c(rep("%9.0g", 4), "%10s"))

  sas <- haven::read_sas(system.file("examples/iris.sas7bdat",
                                     package = "haven"))
  expect_silent(cb <- codebook_table(sas))
  expect_identical(nrow(cb), 5L)
  expect_true("format.sas" %in% names(cb))
})

test_that("metadata from haven can be turned into JSON", {
  dta <- haven::read_dta(system.file("examples/iris.dta", package = "haven"))
  expect_silent(json <- jsonlite::toJSON(
    metadata_list(dta, only_existing = FALSE), auto_unbox = TRUE))
  expect_match(json, "%9.0g", fixed = TRUE)
})

test_that("metadata from haven can be zapped and rescued", {
  dta <- haven::read_dta(system.file("examples/iris.dta", package = "haven"))
  zapped <- zap_attributes(dta, c("haven_meta", "format.stata"))
  expect_false(any(c("haven_meta", "format.stata") %in%
                     names(attributes(zapped$sepallength))))
  expect_identical(rescue_attributes(zapped, dta), dta)
})

test_that("labelled variables without any responses don't cause warnings", {
  x <- data.frame(x = haven::labelled(rep(NA_real_, 3), c(yes = 1)),
                  y = haven::labelled(c(1, 2, NA), c(yes = 1)))
  expect_silent(cb <- codebook_table(x))
  expect_identical(is.na(cb$min), c(TRUE, FALSE))
  expect_identical(is.na(cb$max), c(TRUE, FALSE))
  expect_identical(is.na(cb$median), c(TRUE, FALSE))
})

test_that("user-defined missing values can be summarised", {
  x <- data.frame(
    values = haven::labelled_spss(c(1, 2, 3, 98, 99), c(low = 1, refused = 99),
                                  na_values = c(98, 99)),
    range = haven::labelled_spss(c(1, 2, 3, 98, 99), c(low = 1, refused = 99),
                                 na_range = c(90, Inf)))
  expect_silent(cb <- codebook_table(x))
  expect_identical(cb$name, c("values", "range"))
  expect_equal(cb$n_missing, c(2, 2))
  expect_equal(cb$mean, c(2, 2))
  expect_equal(cb$sd, c(1, 1))
  expect_equal(as.numeric(cb$max), c(3, 3))
  expect_identical(cb$na_values, c("98, 99", NA))
  expect_identical(cb$na_range, c(NA, "90, Inf"))
})

test_that("user-defined missing values do not enter scales", {
  set.seed(1)
  trait <- rnorm(50)
  item <- function() round(3 + trait + rnorm(50, sd = 0.5))
  with_na <- data.frame(s_1 = item(), s_2 = item(), s_3 = item())
  user_defined <- with_na
  with_na$s_1[1:5] <- NA
  user_defined$s_1[1:5] <- 99
  user_defined$s_1 <- haven::labelled_spss(user_defined$s_1, na_values = 99)

  with_na$s <- aggregate_and_document_scale(with_na)
  user_defined$s <- aggregate_and_document_scale(user_defined)
  expect_equal(user_defined$s, with_na$s)

  alpha <- function(x) {
    compute_reliabilities(x)$s$internal_consistency$total$raw_alpha
  }
  expect_equal(alpha(user_defined), alpha(with_na))
})
