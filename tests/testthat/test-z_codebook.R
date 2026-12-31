context("Test codebook")

knitr::opts_chunk$set(error = FALSE)

setup_tmpdir <- function() {
  test_dir <- tempfile("test_codebook")
  stopifnot(dir.create(test_dir))
  setwd(test_dir)
  test_dir <- getwd() # dumb trick to get a proper path without double slashes

  test_dir
}

codebook_wrap <- function(character) {
  knitr::knit(text = paste0("
test0
```{r}
",character,"
```
"), quiet = TRUE, envir = parent.frame())
}

test_that("codebook generation", {
  dir <- setup_tmpdir()
  on.exit({
    unlink(dir, recursive = TRUE)
  })

  data("bfi", package = 'codebook')
  library(dplyr)
  bfi <- bfi %>% select(-starts_with("BFIK_extra"),
                       -starts_with("BFIK_agree"),
                       -starts_with("BFIK_open"))
  bfi$age <- 1:nrow(bfi)
  bfi$abode <- rep("my happy place", times = nrow(bfi))
  bfi$uniq_id <- as.character(1:nrow(bfi))
  expect_silent(md <- codebook_wrap("codebook(bfi, metadata_table = FALSE)"))
  figs <- list.files(paste0(dir, "/figure/"))
  expect_equal(length(figs), 9)
  expect_match(md, "Scale: BFIK_neuro")
  expect_match(md, "Scale: BFIK_consc")
  expect_match(md, "Missing values per variable")
  expect_match(md, "28 completed rows")
  expect_match(md, "application/ld\\+json")
})


test_that("codebook generation without formr", {
  dir <- setup_tmpdir()
  on.exit({
    unlink(dir, recursive = TRUE)
  })
  data("bfi", package = 'codebook')
  library(dplyr)
  bfi <- bfi %>% select(-starts_with("BFIK_extra"),
                       -starts_with("BFIK_agree"),
                       -starts_with("BFIK_open"),
                       -starts_with("BFIK_neuro"),
                       -created,
                       -modified,
                       -ended,
                       -expired)
  bfi$age <- 1:nrow(bfi)
  expect_silent(md <- codebook_wrap('codebook(bfi, survey_repetition = "single",
                               missingness_report = FALSE,
                               metadata_table = FALSE)'))
  figs <- list.files(paste0(dir, "/figure"))
  expect_equal(length(figs), 3)
  expect_match(md, "Scale: BFIK_consc")
  expect_match(md, "application/ld\\+json")
})


test_that("Codebook with retest reliabilities can be computed", {
  dir <- setup_tmpdir()
  on.exit({
    unlink(dir, recursive = TRUE)
  })
  data("bfi", package = "codebook")
  library(dplyr)
  bfi <- bfi %>% select(-starts_with("BFIK_extra"),
                       -starts_with("BFIK_agree"),
                       -starts_with("BFIK_open"),
                       -starts_with("BFIK_consc"))
  expect_silent(bfi2 <- bind_rows(bfi, bfi %>%
                         mutate(created = created + 1e7,
                                ended = ended + 1e7)))


  bfi2$age <- 1:nrow(bfi2)
  bfi2 <- rescue_attributes(bfi2, bfi)

  expect_silent(md <- codebook_wrap('codebook(bfi2,
                               missingness_report = FALSE,
                               metadata_table = FALSE)'))
  figs <- list.files(paste0(dir, "/figure"))
  expect_equal(length(figs), 6)
  expect_match(md, "Scale: BFIK_neuro")
  expect_match(md, "56 completed rows")
})



test_that("Dupes are noticed", {
  dir <- setup_tmpdir()
  on.exit({
    unlink(dir, recursive = TRUE)
  })
  data("bfi", package = "codebook")
  library(dplyr)
  bfi <- bfi %>% select(-starts_with("BFIK_extra"),
                        -starts_with("BFIK_agree"),
                        -starts_with("BFIK_open"),
                        -starts_with("BFIK_consc"))
  expect_silent(bfi2 <- bind_rows(bfi, bfi %>% filter(row_number() < 5)))

  bfi$age <- 1:nrow(bfi)
  expect_error(md <- codebook_wrap('codebook(bfi2,
                               metadata_table = FALSE)'),
               "duplicated rows")
})

test_that("Degenerate cases: Variables with only missing data work", {
  dir <- setup_tmpdir()
  on.exit({
    unlink(dir, recursive = TRUE)
  })
  onlymiss = data.frame(x = rep(NA_real_, 20),
                        y = rep(1, 20),
                        z = rep(NA_real_, 20))
  attributes(onlymiss$x)$label <- "X"
  onlymiss$x <- haven::labelled(onlymiss$x, labels = c("bla" = 1))

  expect_silent(md <- codebook_wrap("codebook(onlymiss,
                               survey_repetition = 'single',
                               missingness_report = FALSE,
                               metadata_table = FALSE,
                               metadata_json = FALSE)"))
  expect_match(md, "non-missing")
})

test_that("Degenerate cases: Odd variables names", {
  dir <- setup_tmpdir()
  on.exit({
    unlink(dir, recursive = TRUE)
  })
  onlymiss = data.frame(SysJustEth02.T1 = rnorm(20),
                        `Über` = rnorm(20),
                        `var/name` = rnorm(20),
                        `reallylongvariablenamethatmayirritateknitrmaybe` =
                          rnorm(20))

  expect_silent(md <- codebook_wrap("codebook(onlymiss,
                               survey_repetition = 'single',
                               missingness_report = FALSE,
                               metadata_table = FALSE,
                               metadata_json = FALSE)"))
})

test_that("HTML is escaped", {
  dir <- setup_tmpdir()
  on.exit({
    unlink(dir, recursive = TRUE)
  })
  data("bfi", package = "codebook")
  library(dplyr)
  funnybiz <- bfi %>% select(-starts_with("BFIK_extra"),
                        -starts_with("BFIK_agree"),
                        -starts_with("BFIK_open"),
                        -starts_with("BFIK_consc")) %>%
    rename(`Not <s>struck</s> scale name` = BFIK_neuro,
           `Not <s>struck</s> item name` = BFIK_neuro_4)

  attributes(funnybiz$`Not <s>struck</s> item name`)$label <-
    "Not <s>struck</s> item label"
  names(attributes(funnybiz$BFIK_neuro_3)$labels)[1] <-
  names(attributes(funnybiz$BFIK_neuro_2R)$labels)[1] <-
  names(attributes(funnybiz$`Not <s>struck</s> item name`)$labels)[1] <-
  attributes(funnybiz$BFIK_neuro_3)$item$choices[[1]] <-
  attributes(funnybiz$BFIK_neuro_2R)$item$choices[[1]] <-
  attributes(funnybiz$`Not <s>struck</s> item name`)$item$choices[[1]] <-
    "Not <s>struck</s> value label"
   attributes(funnybiz$`Not <s>struck</s> item name`)$item$showif <-
    "Not <s>struck</s> showif"

  funnybiz$`Not <s>struck</s> item name 2` <-
    funnybiz$`Not <s>struck</s> item name`
  attributes(funnybiz$`Not <s>struck</s> scale name`)$scale_item_names[3] <-
    "Not <s>struck</s> item name"
  attributes(funnybiz$`Not <s>struck</s> scale name`)$label <-
    "Not <s>struck</s> scale label"

  saveRDS(funnybiz, "funnybiz.rds")
  expect_message(html <- load_data_and_render_codebook("funnybiz.rds",
"---
title: Codebook
---

```{r}
codebook(codebook_data, survey_repetition = 'single',
          reliabilities = list(),
          missingness_report = FALSE,
          metadata_json = FALSE)
```
"))
  html <- paste(readLines(html), collapse = "\n")
  browseURL("codebook.html")
  # browseURL(dir)
  expect_failure(
    expect_match(html, "Not <s>struck</s> item name", fixed = TRUE))
  expect_failure(
    expect_match(html, "Not <s>struck</s> item label", fixed = TRUE))
  expect_failure(
    expect_match(html, "Not <s>struck</s> value label", fixed = TRUE))
  expect_failure(
    expect_match(html, "Not <s>struck</s> showif", fixed = TRUE))
  expect_failure(
    expect_match(html, "Not <s>struck</s> choice label", fixed = TRUE))
  expect_failure(
    expect_match(html, "Not <s>struck</s> scale name", fixed = TRUE))
  expect_failure(
    expect_match(html, "Not <s>struck</s> scale label", fixed = TRUE))
  expect_failure(
    expect_match(html, "<s>", fixed = TRUE))
})

test_that("Codebook with multilevel reliability", {
  dir <- setup_tmpdir()
  on.exit({
    unlink(dir, recursive = TRUE)
  })
  data("bfi", package = "codebook")
  library(dplyr)
  bfi <- bfi %>% select(-starts_with("BFIK_extra"),
                       -starts_with("BFIK_agree"),
                       -starts_with("BFIK_open"),
                       -starts_with("BFIK_consc"))
  fuzz <- function(x) { x + rnorm(length(x)) }
  expect_silent(bfi3 <- bind_rows(bfi,
                 bfi %>% mutate(created = created + 86400 * 1,
                                ended = ended + 86400 * 1),
                 bfi %>% mutate(created = created + 86400 * 2,
                                ended = ended + 86400 * 2),
                 bfi %>% mutate(created = created + 86400 * 3,
                                ended = ended + 86400 * 3),
                 bfi %>% mutate(created = created + 86400 * 4,
                                ended = ended + 86400 * 4),
                 bfi %>% mutate(created = created + 86400 * 5,
                                ended = ended + 86400 * 5)
  ) %>% mutate_at(vars(dplyr::matches("_\\d")), fuzz))
  bfi3 <- rescue_attributes(bfi3, bfi)

  expect_silent(md <- codebook_wrap("codebook(bfi3,
                               metadata_table = FALSE)"))

  figs <- list.files(paste0(dir, "/figure"))
  expect_equal(length(figs), 4)
  expect_match(md, "Scale: BFIK_neuro")
  expect_match(md, "Missing values per variable")
  expect_match(md, "168 completed rows")
})


only_details <- ", survey_repetition = 'single', metadata_table = FALSE,
                   metadata_json = FALSE)"

test_that("Files imported via haven (#80)", {
  dir <- setup_tmpdir()
  on.exit({
    unlink(dir, recursive = TRUE)
  })
  sav <- haven::read_sav(system.file("extdata/darktriad.sav",
                                     package = "codebook"))[1:30, 4:6]
  expect_silent(md <- codebook_wrap("codebook(sav)"))
  expect_match(md, "format.spss")
  expect_match(md, "application/ld\\+json")

  user_na <- data.frame(x = haven::labelled_spss(
    c(1, 1, 2, 99), c(low = 1, high = 2, refused = 99), na_values = c(98, 99)))
  expect_silent(md <- codebook_wrap(paste0("codebook(user_na", only_details)))
  expect_match(md, "1 missing values", fixed = TRUE)
})

test_that("Degenerate cases: Variables without any responses", {
  dir <- setup_tmpdir()
  on.exit({
    unlink(dir, recursive = TRUE)
  })
  empty <- data.frame(x = 1:5, logical = NA, character = NA_character_,
                      factor = factor(NA), date = as.Date(NA))
  expect_silent(md <- codebook_wrap(paste0("codebook(empty", only_details)))
  expect_equal(stringr::str_count(md, "No non-missing values to show"), 4)
})

test_that("value labels are not mistaken for the variable label", {
  dir <- setup_tmpdir()
  on.exit({
    unlink(dir, recursive = TRUE)
  })
  # attributes(x)$label used to match labels, if there was no label
  x <- data.frame(x = haven::labelled(c(111, 222, 222), c(no = 111, yes = 222)))
  expect_silent(md <- codebook_wrap(paste0("codebook(x", only_details)))
  expect_failure(expect_match(md, "\n111 *\n"))
})

test_that("Degenerate cases: Unusual variables", {
  dir <- setup_tmpdir()
  on.exit({
    unlink(dir, recursive = TRUE)
  })
  unusual <- dplyr::tibble(description = c("a", NA, "a"), x = c(1, NA, 3),
                           list = list(1, 2, 3), scaled = scale(c(1, NA, 3)),
                           named = c(a = 1, b = NA, c = 2))
  unusual <- dplyr::group_by(unusual, description)
  expect_silent(md <- codebook_wrap(paste0("codebook(unusual", only_details)))
  for (variable in names(unusual)) {
    expect_match(md, paste0("## ", variable), fixed = TRUE)
  }
})

test_that("Degenerate cases: Long expression instead of a dataset's name", {
  dir <- setup_tmpdir()
  on.exit({
    unlink(dir, recursive = TRUE)
  })
  values <- paste0(rep("a_rather_long_variable_name", 20), 1:20, " = 1:3",
                   collapse = ", ")
  expect_silent(md <- codebook_wrap(paste0("codebook(data.frame(", values, ")",
                                           only_details)))
  expect_equal(length(list.files("figure")), 20)
})

test_that("Objects in the global environment don't interfere", {
  dir <- setup_tmpdir()
  # e.g. rsample::testing() if tidymodels is loaded
  assign("testing", function() {}, envir = globalenv())
  on.exit({
    rm("testing", envir = globalenv())
    unlink(dir, recursive = TRUE)
  })
  mine <- data.frame(my_variable = 1:3)
  expect_silent(md <- codebook_wrap(paste0("codebook(mine", only_details)))
  expect_match(md, "## my_variable", fixed = TRUE)
})

test_that("Survey repetition is not determined by the first user only", {
  dir <- setup_tmpdir()
  on.exit({
    unlink(dir, recursive = TRUE)
  })
  rows <- c(a = 2, b = 5, c = 5)
  created <- as.POSIXct("2020-01-01", tz = "UTC") +
    86400 * unlist(lapply(rows, seq_len))
  survey <- data.frame(session = rep(names(rows), rows), created = created,
                       modified = created + 60, ended = created + 60,
                       expired = as.POSIXct(NA), mood = 1:12)
  expect_silent(md <- codebook_wrap("codebook(survey, metadata_table = FALSE)"))
  expect_match(md, "repeated many times, on average 4 times")
  expect_failure(expect_match(md, "deprecated"))

  survey <- survey[c(1:4), ]
  expect_silent(md <- codebook_wrap("codebook(survey, metadata_table = FALSE)"))
  expect_match(md, "repeated once by 2 out of 2 users")

  # nobody finished
  survey$ended <- as.POSIXct(NA)
  expect_silent(md <- codebook_wrap("codebook(survey, metadata_table = FALSE)"))
  expect_match(md, "0 completed rows")
})

test_that("Markup in the data doesn't break the metadata", {
  dir <- setup_tmpdir()
  on.exit({
    unlink(dir, recursive = TRUE)
  })
  markup <- data.frame(x = factor(c("<s>a</s>", "<s>a</s>", "b")))
  attributes(markup$x)$label <- "</script><s>label"
  expect_silent(md <- codebook_wrap("compact_codebook(markup)"))
  table <- strsplit(md, "Codebook table", fixed = TRUE)[[1]][2]
  table <- strsplit(table, "<script", fixed = TRUE)[[1]][1]
  # also in top_counts, which are derived from the data
  expect_match(table, "&lt;s&gt;: 2|&lt;s&gt;a", perl = TRUE)
  expect_failure(expect_match(table, "<s>", fixed = TRUE))

  json <- stringr::str_match(
    md, "(?s)<script type=\"application/ld\\+json\">(.+?)</script>")[, 2]
  json <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  expect_identical(json$variableMeasured[[1]]$description, "</script><s>label")
  # used to be called results
  expect_identical(json$name, "markup")
})

test_that("Columns can be omitted from the metadata table (#71)", {
  dir <- setup_tmpdir()
  on.exit({
    unlink(dir, recursive = TRUE)
  })
  x <- data.frame(a = 1:3)
  expect_silent(md <- codebook_wrap("codebook_items(x)"))
  expect_match(md, "|hist", fixed = TRUE)
  expect_silent(md <- codebook_wrap(
    "compact_codebook(x, exclude_from_metadata_table = c('hist', 'sd'))"))
  expect_failure(expect_match(md, "\\|hist|\\| *sd"))
  expect_match(md, "|median", fixed = TRUE)
})

test_that("Codebooks can be rendered to formats other than HTML (#55)", {
  skip_if_not(rmarkdown::pandoc_available())
  dir <- setup_tmpdir()
  on.exit({
    unlink(dir, recursive = TRUE)
  })
  writeLines("---
title: Codebook
---

```{r}
x <- data.frame(x = haven::labelled(c(1, 2, 2), c(no = 1, yes = 2)),
                missing = c(1, NA, 3))
codebook::codebook(x)
```", "codebook.Rmd")
  render <- function(format) {
    suppressMessages(rmarkdown::render("codebook.Rmd", format, quiet = TRUE,
                                       envir = new.env()))
  }
  expect_error(render("word_document"), NA)

  md <- paste(readLines(render("github_document")), collapse = "\n")
  # static table
  expect_match(md, "no,<br>2. yes", fixed = TRUE)
  expect_failure(expect_match(md, "<script", fixed = TRUE))
  expect_match(md, "schema.org", fixed = TRUE)
  expect_match(md, "Missing values per variable", fixed = TRUE)
  expect_error(render("md_document"), NA)

  # line breaks would have separated the row
  tex <- readLines(render("latex_document"))
  expect_true(any(grepl("1. no, 2. yes", tex)))
  expect_failure(expect_match(paste(tex, collapse = "\n"), "schema.org"))
})

test_that("Tables are not affected by other table formats", {
  dir <- setup_tmpdir()
  # e.g. set by kableExtra or bookdown
  old <- options(knitr.table.format = "latex")
  on.exit({
    options(old)
    unlink(dir, recursive = TRUE)
  })
  x <- data.frame(x = 1:2)
  attributes(x$x)$label <- "R&D < 5"
  expect_silent(md <- codebook_wrap("codebook(x)"))
  expect_match(md, "|R&amp;D &lt; 5", fixed = TRUE)
  expect_failure(expect_match(md, "tabular", fixed = TRUE))
})

test_that("Tables are not interactive outside of documents", {
  # used to show an error, if webshot was not installed
  expect_s3_class(export_table(data.frame(x = 1)), "knitr_kable")
})

test_that("All columns except the name can be omitted", {
  dir <- setup_tmpdir()
  on.exit({
    unlink(dir, recursive = TRUE)
  })
  columns <- names(codebook_table(iris))
  expect_silent(md <- codebook_wrap(
    "compact_codebook(iris, exclude_from_metadata_table = columns)"))
  expect_match(md, "#Species", fixed = TRUE)
})

test_that("The data don't end up in the codebook as its name", {
  dir <- setup_tmpdir()
  on.exit({
    unlink(dir, recursive = TRUE)
  })
  mine <- data.frame(age = c(23, 31, 45), id = paste0("secret", 1:3))
  for (fun in c("codebook", "compact_codebook")) {
    expect_silent(md <- codebook_wrap(paste0("do.call(", fun, ", list(mine))")))
    expect_failure(expect_match(md, "secret"))
    expect_match(md, "\"name\": \"results\"", fixed = TRUE)
  }
  expect_failure(expect_match(list.files("figure"), "secret"))
})

test_that("Single items are named after the code", {
  dir <- setup_tmpdir()
  on.exit({
    unlink(dir, recursive = TRUE)
  })
  data("bfi", package = "codebook")
  expect_silent(md <- codebook_wrap(
    "codebook_component_single_item(bfi$BFIK_open_1)"))
  expect_match(md, "## bfi$BFIK_open_1 {#bfi_BFIK_open_1", fixed = TRUE)
  expect_silent(md <- codebook_wrap(
    "codebook_component_single_item(bfi$BFIK_open_1, 'Name')"))
  expect_match(md, "## Name {#Name", fixed = TRUE)
})

test_that("Codebooks work after detecting missing values without labels", {
  dir <- setup_tmpdir()
  on.exit({
    unlink(dir, recursive = TRUE)
  })
  spss <- data.frame(
    age = haven::labelled_spss(c(20, 30, 40, 999, NA), na_values = 999),
    mood = haven::labelled_spss(c(1, 2, 98, 99, 1), c(low = 1, high = 2),
                                na_values = c(98, 99)))
  spss <- detect_missing(spss)
  expect_silent(md <- codebook_wrap(paste0("codebook(spss", only_details)))
  expect_equal(stringr::str_count(md, "2 missing values."), 2)
  expect_equal(stringr::str_count(md, "Missing value types"), 2)
})

test_that("Infinite values and identical responses don't stop the codebook", {
  dir <- setup_tmpdir()
  on.exit({
    unlink(dir, recursive = TRUE)
  })
  x <- data.frame(log = log(c(0, 1, 0, 1)), symptom_1 = 0, symptom_2 = 0)
  x$symptom <- aggregate_and_document_scale(x[, c("symptom_1", "symptom_2")])
  md <- codebook_wrap(paste0("codebook(x, reliabilities = list()", only_details))
  expect_match(md, "## log {#log", fixed = TRUE)
  expect_match(md, "Scale: symptom", fixed = TRUE)
})

test_that("Surveys with abandoned attempts were not repeated", {
  dir <- setup_tmpdir()
  on.exit({
    unlink(dir, recursive = TRUE)
  })
  created <- as.POSIXct("2020-01-01", tz = "UTC") + 86400 * 0:4
  survey <- data.frame(session = c("a", "a", "b", "c", "d"), created = created,
                       modified = created + 60, ended = created + 60,
                       expired = as.POSIXct(NA), mood = 1:5)
  survey$ended[1] <- NA
  expect_silent(md <- codebook_wrap("codebook(survey, metadata_table = FALSE)"))
  expect_match(md, "This survey was not repeated")

  # nobody finished, read from a CSV file
  survey$ended <- NA
  expect_silent(md <- codebook_wrap("codebook(survey, metadata_table = FALSE)"))
  expect_match(md, "0 completed rows")
})

test_that("Metadata can't break out of HTML", {
  dir <- setup_tmpdir()
  on.exit({
    unlink(dir, recursive = TRUE)
  })
  x <- data.frame(x = 1:3)
  attributes(x$x)$label <- "See <!-- <script> in the form"
  metadata(x)$identifier <- c("doi:10.1/x\" onmouseover=\"alert(1)",
                              "doi:10.1/a", NA, "other")
  expect_silent(md <- codebook_wrap("compact_codebook(x)"))
  expect_failure(expect_match(md, "\"alert(1)\">", fixed = TRUE))
  expect_match(md, "/10.1/x%22 onmouseover=%22alert(1)\">", fixed = TRUE)
  expect_match(md, "<a href=\"https://dx.doi.org/10.1/a\">doi:10.1/a</a>, other",
               fixed = TRUE)
  json <- stringr::str_match(
    md, "(?s)<script type=\"application/ld\\+json\">(.+?)</script>")[, 2]
  expect_failure(expect_match(json, "<", fixed = TRUE))
  json <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  expect_identical(json$variableMeasured[[1]]$description,
                   "See <!-- <script> in the form")
})

test_that("Factor levels are not shortened after escaping them", {
  dir <- setup_tmpdir()
  on.exit({
    unlink(dir, recursive = TRUE)
  })
  x <- data.frame(x = factor(c("<18", "<18", "R&D")))
  expect_silent(md <- codebook_wrap("codebook_component_single_item(x$x, 'x')"))
  expect_match(md, "&lt;18: 2, R&amp;D: 1", fixed = TRUE)
})
