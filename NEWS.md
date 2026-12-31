# codebook 0.10.2
## Changes
- compatibility with haven 2.6.0, which stores formats and widths in a single S7 attribute. `codebook()`, `codebook_table()`, and `metadata_list()` failed for all files imported with the new version. The columns `format.spss`, `format.stata`, `format.sas`, and `display_width` are still part of the codebook, irrespective of the version of haven (closes #80, thanks to @hadley for the heads-up in #79)
- codebooks can be rendered to Word and `github_document`. The metadata table is static in all formats other than HTML (closes #55)
- new `exclude_from_metadata_table` parameter for `codebook()` and `compact_codebook()` lets you omit columns such as `hist` from the metadata table (closes #71)
- new `unique_values` parameter for `codebook_table()` adds a column with the distinct values or the range of each variable. Off by default, because this can disclose sensitive data (closes #74)
- `zap_attributes()` now only removes the documented attributes by default. It used to remove all attributes, which turned factors and dates into numbers. Use `attributes = NULL` to remove everything. If labels are zapped, the labels that formr stores in the attribute `item` are zapped too
- the minimum, median, and maximum of each variable are formatted separately in the codebook table, with up to two decimals (two significant digits, if they are smaller than 1). Previously, one variable with very small or large values led to scientific notation for all others, e.g. 2.0e+03 for the year 1987

## Bugfixes that affect results
Please check your results, if you used the following functions.

- retest reliabilities (`compute_reliabilities()` with `survey_repetition = "repeated_once"`) were only correct if users were in the same order at both occasions. Users are now matched by `session`. Users who only responded once no longer prevent the computation. Rows of people who did not finish the survey (`ended` is missing) are no longer treated as a measurement occasion
- plots of the responses to a scale (`likert_from_items()`) showed the wrong labels for some items, e.g. agreement as disagreement, if some items of the scale were reversed. They now show the original responses, if the labels were reversed together with the values (e.g. in formr data and by `reverse_labelled_values()`). If items have different labels for the same value, the values are shown instead
- user-defined missing values (SPSS files imported with `user_na = TRUE`)
    - were included in means, standard deviations, etc. in the codebook, as well as in reliabilities and in `aggregate_and_document_scale()`
    - were turned into valid values by `detect_missing()`, unless they were negative, 99, or 999
    - were reversed by `reverse_labelled_values()`
    - were turned into valid values by `zap_labelled()` and `zap_attributes()`
    - led to an error if a variable had several of them
- `reverse_labelled_values()`
    - assigned labels to the wrong values, if they were not evenly spaced or not sorted
    - used values outside the labelled range (e.g. 99 without a label) to determine the range, which shifted all other values. If there is a label for each value from the lowest to the highest, values outside this range are now left alone, with a warning, unless they continue the scale directly
    - turned valid values into missing values, if a value inside the range was defined as missing. Such variables are now left alone, with a warning
- `detect_missing()` could use the same tag for two different kinds of missing values, and dropped attributes with `use_labelled_spss = TRUE`. There is a warning if there are more kinds of missing values than tags
- `likert_from_items()` showed responses without value labels in order of appearance and omitted responses that nobody gave. It no longer fails if only some responses are labelled
- `md_pattern()` counted the row with the totals as an infrequent pattern, if few values were missing
- `codebook()` only used the first user to determine whether a survey was repeated once or many times, and treated a survey as repeated if somebody had started it twice, but finished it once

## Other bugfixes
- plots of partially labelled variables used the wrong bins and didn't label all values (closes #67). Bars for continuous variables with few unique values are no longer too thin to be seen
- `codebook()` no longer fails for
    - variables without any responses, with infinite values, or with different kinds of missing values without labels
    - scales, if all responses are identical
    - variables named `description`, list columns, and grouped data frames
    - surveys that nobody finished
    - long expressions instead of a dataset name, and if an object called `testing` exists (e.g. because tidymodels is loaded)
- `codebook_table()` no longer fails for variables with attributes that are not single values (e.g. after using `scale()` or for nested metadata from Qualtrics). Variable labels that are named strings are shown as labels
- value labels of variables imported via `foreign::read.spss()` are shown as value labels in the codebook table
- the first value label was shown as the variable label, if there was no variable label
- `new_codebook_rmd()` overwrote existing files
- `detect_missing()` ignores numeric variables that are not plain numbers (e.g. periods) and no longer fails for variables that have a range of missing values, but no labels
- `detect_scales()` no longer fails for variables that are not numeric and ignores "scales" with a single item (e.g. `age` and `age_2`)
- `rescue_attributes()` no longer fails if types differ, and restores the type of numbers, if this doesn't change their values
- HTML in factor levels and other attributes is escaped in the metadata table, HTML in labels no longer breaks the JSON-LD
- tables are not affected by the option `knitr.table.format` (e.g. set by kableExtra)
- the dataset is no longer called "results" in `compact_codebook()`. The data themselves are never used as the name, e.g. if `codebook()` is called via `do.call()`
- `label_browser()` and `codebook_browser()` show the dataset that was passed to them, even if it is not in the global environment
- removed deprecated ggplot2 functions in the survey overview

# codebook 0.10.1
## Changes
- inlined previously external data so as not to break on CRAN with unreliable OSF

# codebook 0.10.0
## Changes
- new `exclude_from_detailed_display` parameter for `codebook()` lets you skip detailed graphs and summaries for selected variables while keeping them in the metadata table and JSON-LD (closes #53)
- PDF/LaTeX output support: JSON-LD metadata is automatically disabled for PDF (uses HTML script tags), and the metadata table falls back from DT to `knitr::kable()` (closes #78)
- horizontal scrolling (`scrollX`) for the DT metadata table (closes #58)
- replaced deprecated `ggplot2::qplot()` with `ggplot2::ggplot()`
- updated label browser to use `DT::DTOutput()` / `DT::renderDT()` instead of deprecated shiny equivalents
- bumped minimum versions for DT (>= 0.33) and shiny (>= 1.8.1)

## Bugfixes
- `recursive_escape()` no longer drops names from character vectors (closes #62)
- nested list metadata (e.g. `creator`, `distribution`) is now displayed correctly in the data info section instead of erroring (closes #59 and #60)

# codebook 0.9.6
## Bugfixes
- Language en_GB -> en-GB

# codebook 0.9.5
## Changes
- default to psych for reliability because rosetta/ufs is hard to install
- no longer depends on archived package userfriendlyscience
- can now export PDF/XLSX from static label browser

## Bugfixes
- compatibility with glue 1.8.0
- fixed issues with number of digits in DT, labelled_spss, anonymous multiline aggregation functions

# codebook 0.9.3
## Bugfixes
- clean unloading/reset chunk labels (bug was probably only noticeable when embedding multiple
codebooks in one page)

# codebook 0.9.2
## Changes
- Moved a lot of dependencies to Suggests to make package leaner
- Removed functions related to scaleDiagnosis, which are now implemented in `ufs`
- Updated citation to published paper

## Bugfixes
- compatibility with skimr 2.1.0
- compatibility with vctrs 0.3.0
- compatibility with dplyr 1.0.0
- several small issues closed

# codebook 0.8.2
## Bugfixes
- compatibility with skimr 2.0.0
- compatibility with forcats 0.4.0

# codebook 0.8.1
## Bugfixes
- When errors occurred in the reliability computation, codebook would fail hard. It now fails with a warning
and continues.
- When variables of the same name existed in two datasets described in the same document, figures were overwritten.
  This is no longer the case, paths are dataset-name-prefixed now. Datasets are made "safe" for paths.

# codebook 0.8.0
## Changes
- removed three vignettes
- calculate reliability using `userfriendlyscience` instead of Cronbach's Alpha and correlations
- make it easier to generate compact codebooks
- hide machine-readable metadata in details tags (toggle to view)
- plot number of characters for character variables
- update explanations in web app slightly
- reduce survey-specific language

## Bugfixes
- make it less likely that unique/private values are disclosed (e.g., free text)

# codebook 0.7.6
## Bugfixes
- changed vignette titles (one was duplicated)

# codebook 0.7.5
## Bugfixes
- import/export knit_print generic from knitr

# codebook 0.7.4

## Additions
- Function `new_codebook_rmd` creates a new file in your working directory
with a codebook template.
- Function `metadata` can be used to set dataset-level metadata before rendering
  a codebook (valid attributes will carry over to JSON-LD representation)
- Compliance with Google Dataset Search, see [examples](https://datasetsearch.research.google.com/search?query=site:rubenarslan.github.io)

## Changes
- removed `zap_label` because haven 2.0.0 has this function
- added several functions to add JSON-LD compliant metadata and to show it
  in the codebook
- removed some non-standard attributes from the JSON-LD metadata so that datasets
  will be indexed in Google Dataset Search
- work with haven 2.0.0's changed class names
- play nice with `userfriendlyscience::makeScales` attributes
- improved binning and wrapping in `plot_labelled`
- removed the mice dependency to reduce the number of dependencies

## Bugfixes
- `detect_missing` reset variable label with the new haven version (only between 0.6.3.9000 and 0.7.0, never on CRAN)
- `reverse_labelled_values` mislabelled values, if there were labelled missing values (numbers were correct)

# codebook 0.6.3
## Additions
- Vignettes for
  - documenting the expected attribute structure, how to add metadata in R
  - importing metadata from SPSS or Stata files
  - importing metadata from Qualtrics as made available by `qualtRics` package
- Importing some functions from labelled package to add metadata
- Default method for haven::as_factor when labelled class is absent
  
## Changes
- Changed the scale summary, so that Likert plots and distributions are shown
  on the first tab. Reliability now hidden under "Reliability details".
- removed unnecessary `readr` dependency.

## Bugfixes
- summarising factors in a table
- turning off components of the codebook without empty strings being echoed
- allow using variable and value labels in the absence of the labelled class
  (as imported by rio for example)

# codebook 0.6.2
## Additions
- Three RStudio Addin Shinyapps to browse variable labels and codebook. 

## Bug fix
- Specify a mice dependency that doesn't break degenerate test cases.

# codebook 0.5.9
## Additions
- plot_labelled now makes better plots for numeric variables
- codebook generation has been parallelised using the future package. By calling
  e.g. `plan(multicore(workers = 4))` before the codebook function, the 
  computation of reliabilities and the generation of scale and item summaries
  will happen in parallel. For this to work with plots, you have to choose a 
  graphics device in knitr that supports parallelisation, by calling e.g. 
  `opts_chunk$set(dev = "CairoPNG")`.
- for variables that store multiple multiple choice values comma-separated, 
  we now separate the values before plotting, if that item attribute
  `attributes(item)$item$type` contains "multiple"
- make it easier to trace which variable in a dataset cannot be summarised
- added and document `aggregate_and_document_scale` for people who don't import
  data via formr.org and want reliabilities to be calculated automatically
- use `rio` to import all kinds of file formats in the webapp

## Bug fixes
- fix bugs in plot_labelled
- fix bugs when variables are entirely missings
- escape HTML in various labels, use safe names for anchors, figures
- reliability functions no longer garble names
- require skimr >= 1.0.2 and ggplot2 >= 2.0.0

# codebook 0.5.8
- don't write files into anything but tempdir

# codebook 0.5.7
- changed description and documentation

# codebook 0.5.6
- changed license to MIT

# codebook 0.5.5
- improved documentation
- more tests

# codebook 0.4.4
- wrote some tests
- tried to please goodpractice::gp()
- removed some cruft
