test_that("reverse labelled values", {
  x <- haven::labelled(rep(1:3, each = 3), c(Bad = 1, Good = 5))
  expect_silent(reversed <- reverse_labelled_values(x))
  expect_identical(attributes(reversed)$labels, c(Bad = 5L, Good = 1L))
  expect_equal(vctrs::vec_data(reversed)[[1]], 5)
  expect_equal(vctrs::vec_data(reversed)[[4]], 4)
  expect_equal(vctrs::vec_data(reversed)[[9]], 3)

  x <- haven::labelled(rep(1:3, each = 3), c(Missing = NA_real_))
  expect_warning(reversed <- reverse_labelled_values(x), "values outside")
  expect_identical(attributes(reversed)$labels, c(Missing = NA_integer_))
  expect_failure(expect_equal(vctrs::vec_data(reversed)[[1]], 5))
  expect_failure(expect_equal(vctrs::vec_data(reversed)[[4]], 4))
  expect_failure(expect_equal(vctrs::vec_data(reversed)[[9]], 3))

  x <- haven::labelled(rep(1:3, each = 3), c(Bad = 1, Good = 5))
  expect_silent(reversed <- reverse_labelled_values(x))
  expect_identical(attributes(reversed)$labels, c(Bad = 5L, Good = 1L))
  expect_equal(vctrs::vec_data(reversed)[[1]], 5)
  expect_equal(vctrs::vec_data(reversed)[[4]], 4)
  expect_equal(vctrs::vec_data(reversed)[[9]], 3)

  x <- haven::labelled(rep(1:3, each = 3), c(Bad = 1, Medium = 2, Good = 3))
  expect_silent(reversed <- reverse_labelled_values(x))
  expect_identical(attributes(reversed)$labels,
                   c(Bad = 3L, Medium = 2L, Good = 1L))
  expect_equal(vctrs::vec_data(reversed)[[1]], 3)
  expect_equal(vctrs::vec_data(reversed)[[4]], 2)
  expect_equal(vctrs::vec_data(reversed)[[9]], 1)

  x <- haven::labelled(rep(1:3, each = 3), c(Missing = NA_real_))
  expect_warning(reversed <- reverse_labelled_values(x), "values outside")
  expect_identical(attributes(reversed)$labels, c(Missing = NA_integer_))
  expect_equal(vctrs::vec_data(reversed)[[1]], 3)
  expect_equal(vctrs::vec_data(reversed)[[4]], 2)
  expect_equal(vctrs::vec_data(reversed)[[9]], 1)

  x <- haven::labelled(c("herp", "derp", "jerk"), c("Herpetologist" = "herp"))
  expect_warning(reversed <- reverse_labelled_values(x), "not numeric")
  expect_identical(x, reversed)

  x <- haven::labelled(rep(1:3, each = 3), c(Missing = NA_real_))
  expect_warning(reversed <- reverse_labelled_values(x), "values outside")
  expect_identical(attributes(reversed)$labels, c(Missing = NA_integer_))
  expect_equal(vctrs::vec_data(reversed)[[1]], 3)
  expect_equal(vctrs::vec_data(reversed)[[4]], 2)
  expect_equal(vctrs::vec_data(reversed)[[9]], 1)

  x <- rep(1:3, each = 3)
  expect_warning(reversed <- reverse_labelled_values(x), "values outside")
  expect_null(attributes(reversed)$labels)
  expect_equal(vctrs::vec_data(reversed)[[1]], 3)
  expect_equal(vctrs::vec_data(reversed)[[4]], 2)
  expect_equal(vctrs::vec_data(reversed)[[9]], 1)

  x <- factor(rep(1:3, each = 3), levels = 1:5, labels = letters[1:5])
  expect_warning(reversed <- reverse_labelled_values(x), "factor")
  expect_identical(names(attributes(reversed)$labels), letters[1:5])
  expect_equivalent(attributes(reversed)$labels, 5:1)
  expect_equal(vctrs::vec_data(reversed)[[1]], 5)
  expect_equal(vctrs::vec_data(reversed)[[4]], 4)
  expect_equal(vctrs::vec_data(reversed)[[9]], 3)


  x <- haven::labelled(c(rep(1:3, each = 3), NA_real_), c(Bad = 1, Good = 5,
                                                          Missing = NA_real_))
  expect_silent(reversed <- reverse_labelled_values(x))
  expect_identical(attributes(reversed)$labels, c(Bad = 5, Good = 1,
                                                  Missing = NA_real_))
  expect_equal(vctrs::vec_data(reversed)[[1]], 5)
  expect_equal(vctrs::vec_data(reversed)[[4]], 4)
  expect_equal(vctrs::vec_data(reversed)[[9]], 3)

  x <- haven::labelled(c(rep(1:3, each = 3), haven::tagged_na("a"), haven::tagged_na("b")), c(Bad = 1, Good = 5,
                  Missing_a = haven::tagged_na("a"),
                  Missing_b = haven::tagged_na("b")))
  expect_silent(reversed <- reverse_labelled_values(x))
  expect_identical(attributes(reversed)$labels, c(Bad = 5, Good = 1,
                                          Missing_a = haven::tagged_na("a"),
                                          Missing_b = haven::tagged_na("b")))
  expect_equal(vctrs::vec_data(reversed)[[1]], 5)
  expect_equal(vctrs::vec_data(reversed)[[4]], 4)
  expect_equal(vctrs::vec_data(reversed)[[9]], 3)

  x <- haven::labelled(c(rep(1:3, each = 3), NA_real_), c(Bad = 1, Ugh = 2,
                                                          Meh = 3, Mhh = 4,
                                                          Good = 5,
                                                          Missing = NA_real_))
  expect_silent(reversed <- reverse_labelled_values(x))
  expect_identical(attributes(reversed)$labels, c(Bad = 5, Ugh = 4,
                                                  Meh = 3, Mhh = 2,
                                                  Good = 1,
                                                  Missing = NA_real_))
  expect_equal(vctrs::vec_data(reversed)[[1]], 5)
  expect_equal(vctrs::vec_data(reversed)[[4]], 4)
  expect_equal(vctrs::vec_data(reversed)[[9]], 3)
})

test_that("labels still fit the reversed values", {
  # not evenly spaced
  x <- haven::labelled(c(1, 2, 3, 4, 5), c(never = 1, rarely = 2, always = 5))
  reversed <- reverse_labelled_values(x)
  expect_equal(vctrs::vec_data(reversed), 5:1)
  expect_equal(attributes(reversed)$labels, c(never = 5, rarely = 4, always = 1))

  # not sorted
  x <- haven::labelled(c(1, 3, 5), c(high = 5, low = 1, mid = 3))
  reversed <- reverse_labelled_values(x)
  expect_equal(attributes(reversed)$labels, c(high = 1, low = 5, mid = 3))
  expect_equal(as.character(as_factor(reversed)), as.character(as_factor(x)))

  # values outside the labelled range, not all values are labelled
  x <- haven::labelled(c(1, 2, 7), c(a = 1, b = 2, c = 4))
  expect_warning(reversed <- reverse_labelled_values(x), "outside")
  expect_equal(vctrs::vec_data(reversed), c(7, 6, 1))
  expect_equal(attributes(reversed)$labels, c(a = 7, b = 6, c = 4))
})

test_that("stray values don't affect how fully labelled items are reversed", {
  labels <- c(a = 1, b = 2, c = 3, d = 4, e = 5)
  reverse <- function(x) {
    expect_warning(reversed <- reverse_labelled_values(
      haven::labelled(x, labels)), "outside")
    expect_equal(attributes(reversed)$labels,
                 c(a = 5, b = 4, c = 3, d = 2, e = 1))
    vctrs::vec_data(reversed)
  }
  expect_equal(reverse(c(1, 2, 3, 4, 9)), c(5, 4, 3, 2, 9))
  expect_equal(reverse(c(1, 2, 3, 4, 5, 99, NA)), c(5, 4, 3, 2, 1, 99, NA))
  expect_equal(reverse(c(1, 2, 3, 4, -1)), c(5, 4, 3, 2, -1))
})

test_that("valid values are not turned into missing values", {
  # 5 would be reversed to 4
  x <- haven::labelled_spss(1:8 + 0, stats::setNames(1:8 + 0, letters[1:8]),
                            na_values = 4)
  expect_warning(reversed <- reverse_labelled_values(x), "defined as missing")
  expect_identical(reversed, x)
})

test_that("user-defined missing values are not reversed", {
  x <- haven::labelled_spss(c(1, 2, 3, 99), c(low = 1, high = 3, refused = 99),
                            na_values = 99)
  expect_silent(reversed <- reverse_labelled_values(x))
  expect_equal(vctrs::vec_data(reversed), c(3, 2, 1, 99))
  expect_equal(attributes(reversed)$labels, c(low = 3, high = 1, refused = 99))
  expect_identical(is.na(reversed), is.na(x))
})

test_that("reversing works without any responses", {
  expect_warning(reversed <- reverse_labelled_values(c(NA_real_, NA_real_)),
                 "outside")
  expect_identical(reversed, c(NA_real_, NA_real_))
})

test_that("warnings don't contain the data", {
  expect_warning(do.call(reverse_labelled_values, list(c(11, 12, 17))),
                 "^x: There are values outside")
})

test_that("labels for a part of the scale don't determine the range", {
  for (labels in list(c(`not at all` = 1, hardly = 2), c(a = 6, b = 7),
                      c(a = 3, b = 4, c = 5))) {
    expect_warning(reversed <- reverse_labelled_values(
      haven::labelled(1:7 + 0, labels)), "outside")
    expect_equal(vctrs::vec_data(reversed), 7:1)
    expect_equal(attributes(reversed)$labels, 8 - labels)
  }
})
