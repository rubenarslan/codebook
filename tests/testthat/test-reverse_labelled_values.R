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

  # values outside the labelled range
  x <- haven::labelled(c(1, 2, 7), c(a = 1, b = 2, c = 3, d = 4))
  expect_warning(reversed <- reverse_labelled_values(x), "outside")
  expect_equal(vctrs::vec_data(reversed), c(7, 6, 1))
  expect_equal(attributes(reversed)$labels, c(a = 7, b = 6, c = 5, d = 4))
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
