# taken from brms https://github.com/paul-buerkner/brms/blob/master/R/misc.R

stop2 <- function(...) {
  stop(..., call. = FALSE)
}

require_package <- function(package) {
  if (!requireNamespace(package, quietly = TRUE)) {
    stop2("Please install the '", package, "' package.")
  }
  invisible(TRUE)
}

# taken from mice to reduce dependencies
# https://github.com/stefvanbuuren/mice
md.pattern <- function(x, plot = FALSE)
{
  if (plot != FALSE) {
    stop("Please use the original mice::md.pattern function for plots.")
  }
  if (!(is.matrix(x) || is.data.frame(x)))
    stop("Data should be a matrix or dataframe")
  if (ncol(x) < 2)
    stop("Data should have at least two columns")
  R <- is.na(x)
  nmis <- colSums(R)
  R <- matrix(R[, order(nmis)], dim(x))
  pat <- apply(R, 1, function(x) paste(as.numeric(x), collapse = ""))
  sortR <- matrix(R[order(pat), ], dim(x))
  if (nrow(x) == 1) {
    mpat <- is.na(x)
  }
  else {
    mpat <- sortR[!duplicated(sortR), ]
  }
  if (all(!is.na(x))) {
    message(" /\\     /\\\n{  `---'  }\n{  O   O  }\n==>  V <==")
    message("  No need for mice. This data set is completely observed.\n")
    message(" \\  \\|/  /\n  `-----'\n\n")
    mpat <- t(as.matrix(mpat, byrow = TRUE))
    rownames(mpat) <- table(pat)
  }
  else {
    if (is.null(dim(mpat))) {
      mpat <- t(as.matrix(mpat))
    }
    rownames(mpat) <- table(pat)
  }
  r <- cbind(abs(mpat - 1), rowSums(mpat))
  r <- rbind(r, c(nmis[order(nmis)], sum(nmis)))
  r
}


#' Missing data patterns
#'
#' Generate missingness patterns using a function borrowed from mice,
#' with options to reduce the complexity of the output.
#'
#' @param data the dataset
#' @param omit_complete defaults to TRUE, omitting variables without missing values
#' @param min_freq minimum number of rows to have this missingness pattern
#' @export
#' @examples
#' data("bfi", package = 'psych')
#' md_pattern(bfi)
#' md_pattern(bfi, omit_complete = FALSE, min_freq = 0.2)
md_pattern <- function(data, omit_complete = TRUE, min_freq = 0.01) {
  data <- as_plain_columns(data)
  for (i in seq_along(names(data))) {
    # mice::md.pattern coerces character/factor to NA
    if(!is.numeric(data[[i]])) {
      data[[i]] <- ifelse(is.na(data[[i]]), NA_real_, 1)
    }
  }
  # make sure that variables don't clash with the columns that we add
  reserved <- c("description", "var_miss", "n_miss")
  names(data) <- make.unique(c(reserved, names(data)))[-seq_along(reserved)]
  if (sum(is.na(data)) == 0) {
    message("No missing values.")
  } else if (ncol(data) == 1) {
    message("Only one column.")
  } else {
    md_pattern <- suppressMessages(md.pattern(data, plot = FALSE))
    n_miss <- rownames(md_pattern)
    if (is.null(n_miss)) {
      n_miss <- rep(0, nrow(md_pattern))
    }
    colnames(md_pattern)[ncol(md_pattern)] <- "var_miss"
    rownames(md_pattern) <- NULL
    if (omit_complete) {
      missing_by_var <- md_pattern[nrow(md_pattern), ]
      md_pattern <- md_pattern[, missing_by_var > 0]
    }
    md_pattern <- tibble::as_tibble(md_pattern)
    stopifnot(!exists("n_miss", md_pattern))
    md_pattern$n_miss <- as.numeric(n_miss)
    md_pattern$n_miss[nrow(md_pattern)] <-
      md_pattern$var_miss[nrow(md_pattern)]
    stopifnot(!exists("description", md_pattern))
    md_pattern$description <- paste0("Missing values in ", md_pattern$var_miss,
                                     " variables")
    md_pattern$description[nrow(md_pattern)] <- "Missing values per variable"
    md_pattern <- md_pattern[, c(ncol(md_pattern), 1:(ncol(md_pattern) - 1))]

    # the last row contains the totals, it's not a pattern and always shown
    is_infrequent <- md_pattern$n_miss / nrow(data) < min_freq
    is_infrequent[length(is_infrequent)] <- FALSE
    other <- md_pattern[is_infrequent, -1]
    other_sums <- dplyr::summarise_all(other, sum)
    md_pattern <- md_pattern[!is_infrequent, ]
    md_pattern <- md_pattern[order(md_pattern$n_miss, decreasing = TRUE), ]
    if (other_sums$n_miss > 0) {
      other_sums$description <- paste0(nrow(other),
                                       " other, less frequent patterns")
      md_pattern <- dplyr::bind_rows(md_pattern, other_sums)
    }
    md_pattern
  }
}



#' How many surveys were ended?
#'
#' Just a simple to check how many times a survey (e.g. diary)
#' was finished. It defaults to checking the "ended" variable for this.
#'
#' @param survey which survey are you asking about?
#' @param variable which variable should be filled out, defaults to "ended"
#' @export
#' @examples
#' survey <- data.frame(ended = c("2016-05-28 10:11:00", NA, "2016-05-30 11:18:28"))
#' ended(survey = survey)
ended <- function(survey, variable = "ended") {
  sum(!is.na(survey[[variable]]))
}

#' How many surveys were expired?
#'
#' Just a simple to check how many times a survey (e.g. diary)
#' has expired (i.e. user missed it). It defaults to checking the "expired" variable for this.
#'
#' @param survey which survey are you asking about?
#' @param variable which variable should be filled out, defaults to "expired"
#' @export
#' @examples
#' survey <- data.frame(expired = c(NA, "2016-05-29 10:11:00", NA))
#' expired(survey = survey)
expired <- function(survey, variable = "expired") {
  ended(survey, variable)
}

#' How many surveys were modified?
#'
#' Just a simple to check how many times a survey (e.g. diary)
#' has expired (i.e. user missed it). It defaults to checking the "expired" variable for this.
#'
#' @param survey which survey are you asking about?
#' @param variable which variable should be filled out, defaults to "modified"
#' @export
#' @examples
#' survey <- data.frame(modified = c(NA, "2016-05-29 10:11:00", NA))
#' modified(survey = survey)
modified <- function(survey, variable = "modified") {
  ended(survey, variable)
}


export_table <- function(df) {
  if (output_supports_widgets() && requireNamespace("DT", quietly = TRUE)) {
    DT::formatSignif(DT::datatable(df,
                  filter = "top", extensions = 'Buttons',
                  escape = FALSE,
                  rownames = FALSE,
                  options = list(
                    dom = 'Bfrtip',
                    buttons = c('copy', 'csv', 'excel', 'pdf', 'print'),
                    pageLength = 200,
                    scrollX = TRUE
                  )), intersect(names(df), c("complete_rate",
                                                 "mean", "sd")))
  } else {
    markdown_table(df)
  }
}

# Partials are written in Markdown, so tables have to be in Markdown too, even if
# another format is the default (e.g. kableExtra and bookdown change it).
markdown_table <- function(df, ...) {
  knitr::kable(df, format = "markdown", ...)
}

is_attribute_set <- function(attribute, data) {
  !is.null(attr(data, attribute, exact = TRUE))
}


is_formr_survey <- function(results) {
  exists("session", results) &&
  exists("created", results) &&
  exists("modified", results) &&
  exists("ended", results) &&
  exists("expired", results)
}


could_disclose_unique_values <- function(x) {
  disclosing <- FALSE
  if (is.list(x)) {
    disclosing <- TRUE # could contain anything
  } else if (!is.numeric(x) && !all(is.na(x))) {
      if (stats::median(table(x)) == 1) {
      disclosing <- TRUE # most values are unique
    } else {
      if (is.factor(x)) { # factors have defined levels, so unlikely to disclose
        if (dplyr::n_distinct(x) > 40) {
          disclosing <- TRUE
        }
      } else if (dplyr::n_distinct(x) > 20) {
        disclosing <- TRUE # too many different values, might contain free text
      }
    }
  }
  disclosing
}


is_numeric_or_time_var <- function(x) {
  is.numeric(x) ||
    inherits(x, c("POSIXt", "POSIXct", "POSIXlt", "Date", "difftime")) ||
    methods::is(x, "Timespan")
}

# Turn the code for an argument into a name. deparse() returns several strings for
# long expressions. If a function is called via do.call() or rlang::exec(), there is
# no code, but only the data themselves. They must not end up in a codebook.
deparse_to_string <- function(expr, fallback = "data") {
  if (contains_data(expr)) {
    return(fallback)
  }
  paste(trimws(deparse(expr, width.cutoff = 500L)), collapse = " ")
}

# Code consists of symbols, calls, and single values such as 1 or "a"
contains_data <- function(expr) {
  if (is.call(expr) || is.pairlist(expr)) {
    for (i in seq_along(expr)) {
      # empty arguments as in data[1:3, ] are fine
      if (!identical(expr[[i]], quote(expr = )) && contains_data(expr[[i]])) {
        return(TRUE)
      }
    }
    return(FALSE)
  }
  !(is.symbol(expr) || is.null(expr) ||
      (is.atomic(expr) && length(expr) <= 1) ||
      inherits(expr, "srcref"))
}

# Some functions return vectors with additional structure, e.g. scale() returns a
# matrix with one column, ts() a time series, and others named vectors. For our
# purposes, these are ordinary variables, but the structure gets in the way when
# we subset the variable or want to restore its attributes.
as_plain_vector <- function(x) {
  structural <- c("names", "dim", "dimnames", "tsp")
  if (!is.atomic(x) || NCOL(x) > 1 ||
      !any(structural %in% names(attributes(x)))) {
    return(x)
  }
  if (stats::is.ts(x)) {
    class(x) <- setdiff(class(x), "ts")
  }
  attributes(x)[structural] <- NULL
  x
}

# Grouped data frames would be summarised by group, but a codebook describes the
# whole dataset.
as_plain_columns <- function(data) {
  if (inherits(data, c("grouped_df", "rowwise_df"))) {
    metadata <- metadata(data)
    data <- dplyr::ungroup(data)
    metadata(data) <- metadata
  }
  for (i in seq_along(data)) {
    plain <- as_plain_vector(data[[i]])
    if (!identical(attributes(plain), attributes(data[[i]]))) {
      data[[i]] <- plain
    }
  }
  data
}

# HTML markup works in HTML documents and in the flavours of Markdown that will
# be turned into HTML later on (e.g. github_document)
output_supports_html <- function() {
  !isTRUE(getOption("knitr.in.progress")) || knitr::is_html_output()
}

# Interactive tables and scripts only work, if we directly produce an HTML
# document. Otherwise (also outside of documents), knitr tries to take a screenshot
# or fails.
output_supports_widgets <- function() {
  isTRUE(getOption("knitr.in.progress")) &&
    knitr::is_html_output(excludes = c("markdown", "gfm", "epub", "epub2"))
}

# GitHub shows the content of script elements in Markdown documents as text
keeps_script_tags <- function() {
  !isTRUE(knitr::pandoc_to() %in% c("gfm", "markdown_github", "commonmark"))
}
