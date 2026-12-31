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
