
#' Codebook metadata table
#'
#' will generate a table combining metadata from variable attributes
#' with data summaries generated using [skimr::skim()]
#'
#' @param results a data frame, ideally with attributes set on variables
#' @param unique_values if `TRUE`, a column `unique_values` lists the distinct
#' values of character, factor, logical, and labelled variables, and the range
#' for other numbers and times. Think about privacy before you share such a table:
#' it can contain e.g. free text responses and identifiers.
#' @param max_unique_values if there are more distinct values than this, the rest
#' are omitted from `unique_values`, as indicated by `[...]`
#'
#' @export
#' @examples
#' data("bfi")
#' codebook_table(bfi)
#' codebook_table(data.frame(geo = c("GBR", "DEU"), value = 1:2),
#'                unique_values = TRUE)
codebook_table <- function(results, unique_values = FALSE,
                           max_unique_values = 10) {
  results <- as_plain_columns(results)
  skimmed <- skim_to_wide_labelled(results)
  metadata <- gather_variable_metadata(results)

  metadata <- dplyr::left_join(metadata,
                               skimmed,
                               by = c("name" = "skim_variable"))
  if (unique_values) {
    metadata$unique_values <- vapply(results, summarise_unique_values,
                                     character(1), max_unique_values,
                                     USE.NAMES = FALSE)
  }
  order <- c("name", "label", "type", "type_options", "data_type", "ordered",
             "value_labels",  "optional", "showif",
             "scale_item_names",
             "value", "item_order", "block_order", "class",
             "n_missing", "complete_rate", "n_unique", "unique_values", "empty",
             "top_counts", "count", "min",  "median", "max",
             "mean", "sd", "whitespace", "n_value_labels", "hist")
  not_all_na <- function(x) { !all(is.na(x)) && !is.null(unlist(x)) }
  cols <- setdiff(union(
    intersect(order, names(metadata)), # order
    setdiff(names(metadata), order)), # include other cols
    c("choice_list"))

  metadata <- dplyr::select(metadata, dplyr::all_of(cols))
  metadata <- dplyr::select_if(metadata, not_all_na )
  if (!exists("label", metadata)) {
    metadata$label <- NA_character_
  }
  metadata
}

summarise_unique_values <- function(x, max_unique_values) {
  if (is.list(x) || isS4(x)) {
    return(NA_character_)
  }
  is_range <- is_numeric_or_time_var(x) && !has_labels(x)
  if (is.factor(x)) {
    x <- droplevels(x)
  }
  x <- sort(unique(x[!is.na(x)]))
  if (length(x) == 0) {
    NA_character_
  } else if (is_range) {
    limits <- x[c(1, length(x))] # is sorted, range() would lose the class of times
    limits <- if (is.numeric(x)) as.character(limits) else trimws(format(limits))
    paste(unique(limits), collapse = " - ")
  } else {
    if (haven::is.labelled(x)) {
      x <- vctrs::vec_data(x)
    }
    paste(c(as.character(utils::head(x, max_unique_values)),
            if (length(x) > max_unique_values) "[...]"), collapse = ", ")
  }
}

gather_variable_metadata <- function(results) {
  metadata <- purrr::map_dfr(results, attribute_summary, .id = "name")
  stopifnot(nrow(metadata) == ncol(results))
  metadata
}


# haven >= 2.6.0 no longer sets separate attributes such as `format.spss` and
# `display_width`, but stores this information in one S7 object in the
# `haven_meta` attribute. Tables and JSON cannot hold such an object, so we
# translate it back to the attributes that older versions of haven set.
# S7 properties are stored as attributes, so that this neither requires S7 nor a
# recent version of haven.
unpack_haven_meta <- function(attribs) {
  meta <- attribs$haven_meta
  attribs$haven_meta <- NULL
  if (is.null(meta)) {
    return(attribs)
  }
  vendor <- stringr::str_match(class(meta)[1], "meta_var_([a-z]+)$")[, 2]
  # properties that are not set are not atomic
  meta <- purrr::keep(attributes(meta), ~ is.atomic(.) && length(.) == 1)
  if (!is.na(vendor) && !is.null(meta$format)) {
    attribs[[paste0("format.", vendor)]] <- meta$format
  }
  # 8 is the default in SPSS, older versions of haven did not report it either
  if (!is.null(meta$display_width) && meta$display_width != 8) {
    attribs$display_width <- meta$display_width
  }
  attribs
}

# Attributes can be anything, but only single values fit in a table cell. We
# collapse longer vectors (e.g. the SPSS na_values) and drop what cannot be shown
# (e.g. functions, matrices). Named lists are kept, because each element gets its
# own column, unless keep_lists is FALSE.
as_table_cells <- function(x, keep_lists = TRUE) {
  cells <- lapply(x, function(cell) {
    if (keep_lists && is.list(cell) && !is.null(names(cell)) &&
        all(nzchar(names(cell)))) {
      cell
    } else {
      as_text(cell)
    }
  })
  cells[!vapply(cells, is.null, logical(1))]
}

# Turn whatever there is into a single string, NULL if this is not possible
as_text <- function(x) {
  if (is.list(x)) {
    x <- unlist(lapply(x, as_text))
  }
  if (!is.atomic(x) || length(x) == 0 || !is.null(dim(x))) {
    NULL
  } else if (length(x) == 1) {
    as.character(x) # without a name, it would be mistaken for the attribute's name
  } else if (is.null(names(x))) {
    paste(as.character(x), collapse = ", ")
  } else {
    is_named <- !names(x) %in% c("", NA)
    paste0(ifelse(is_named, paste0(names(x), " = "), ""), as.character(x),
           collapse = ", ")
  }
}

# formr and others keep the response options in the item's attributes. We only need
# them, if there are no value labels, and can only show them, if they are simple.
choices_to_labels <- function(choices) {
  is_simple <- length(choices) > 0 && !is.null(names(choices)) &&
    all(vapply(choices, function(x) is.atomic(x) && length(x) == 1, logical(1)))
  if (is_simple) {
    paste(paste0(names(choices), ". ", vapply(choices, as.character, "")),
          collapse = ",\n")
  }
}

attribute_summary <- function(var) {
  x <- attributes(var)
  if (is.null(x)) {
    return(data.frame(label = NA_character_, stringsAsFactors = FALSE))
  }
  x <- unpack_haven_meta(x)
  if (exists("class", x)) {
    x$class <- NULL
  }
  if (exists("tzone", x)) {
    x$tzone <- NULL
  }
  if (exists("label", x)) {
    if (exists("item", x)) {
      if (exists("label", x$item)) {
        x$item$label <- NULL
      }
      if (exists("label_parsed", x$item)) {
        x$item$label_parsed <- NULL
      }
    }
  }
  if (exists("value.labels", x) && !exists("levels", x) &&
      !exists("labels", x)) {
    # as set by foreign::read.spss()
    x$labels <- x$value.labels
    x$value.labels <- NULL
  }
  if (exists("levels", x)) {
    x$value_labels <- paste(paste0(seq_len(length(x$levels)), ". ", x$levels),
                            collapse = ",\n")
    x$levels <- NULL
  } else if (exists("labels", x)) {
    if (!is.null(names(x$labels))) {
      x$value_labels <- paste(paste0(x$labels, ". ", names(x$labels)),
                              collapse = ",\n")
    } else {
      x$value_labels <- paste(x$labels, collapse = ",\n")
    }
    x$labels <- NULL
  }
  if (exists("item", x) && exists("choices", x$item)) {
    if (!exists("value_labels", x)) {
      x$value_labels <- choices_to_labels(x$item$choices)
    }
    x$item$choices <- NULL
  }

  if (exists("item", x) && exists("name", x$item)) {
    x$item$name <- NULL
  }
  if (exists("scale_item_names", x)) {
    x$scale_item_names <- paste(x$scale_item_names, collapse = ", ")
  }
  # e.g. named vectors, scale(), and ts()
  x[c("names", "dim", "dimnames", "tsp")] <- NULL
  # e.g. the attribute item is a list, which can contain a list itself
  x <- as_table_cells(purrr::flatten(as_table_cells(x)))
  x <- as_table_cells(purrr::flatten(x), keep_lists = FALSE)
  if (length(x) == 0) {
    return(data.frame(label = NA_character_, stringsAsFactors = FALSE))
  }
  names(x) <- make.unique(names(x))
  tibble::as_tibble(x)
}

#' Define skimmers for haven_labelled variables
#'
#' Variables labelled using the haven_labelled class are special
#' because the underlying data can be numeric or character. This skimmers summarises
#' both and leaves non-pertinent columns missings.
#'
#' @importFrom vctrs vec_data
#' @param column the column to skim
#'
#' @exportS3Method skimr::get_skimmers haven_labelled
get_skimmers.haven_labelled <- function(column) {
  haven_labelled_sfl
}

# User-defined missing values (e.g. 99 in SPSS) are missing according to is.na(),
# but functions such as mean() treat them as ordinary numbers. That is why we have
# to remove them, before we summarise labelled variables.
summarise_labelled <- function(x, fun, missing = NA_real_) {
  if (typeof(x) == "character") {
    return(missing)
  }
  x <- vctrs::vec_data(x)[!is.na(x)]
  if (length(x) == 0) {
    missing
  } else {
    fun(x)
  }
}

haven_labelled_sfl <- skimr::sfl(
  skim_type = "haven_labelled",
  mean = ~ summarise_labelled(., mean),
  sd = ~ summarise_labelled(., stats::sd),
  min = ~ ifelse(typeof(.) != "character",
                 summarise_labelled(., min),
                 skimr::get_one_default_skimmer("character")$min(.)),
  median = ~ summarise_labelled(., stats::median),
  max = ~ ifelse(typeof(.) != "character",
                 summarise_labelled(., max),
                 skimr::get_one_default_skimmer("character")$max(.)),
  empty = ~ ifelse(typeof(.) != "character",
                   NA_integer_,
                   skimr::get_one_default_skimmer("character")$empty(.)),
  n_unique = ~ ifelse(typeof(.) != "character",
                      NA_integer_,
                      skimr::get_one_default_skimmer("character")$n_unique(.)),
  whitespace = ~ ifelse(typeof(.) != "character",
                        NA_integer_,
                        skimr::get_one_default_skimmer("character")$whitespace(.)),
  n_value_labels = ~ length(labelled::val_labels(.)),
  hist = ~ summarise_labelled(., skimr::inline_hist, missing = NA_character_)
)

#' Define skimmers for haven_labelled_spss variables
#'
#' Variables labelled using the haven_labelled_spss class are special
#' because the underlying data can be numeric or character. This skimmers summarises
#' both and leaves non-pertinent columns missings.
#'
#' @param column the column to skim
#'
#' @exportS3Method skimr::get_skimmers haven_labelled_spss
get_skimmers.haven_labelled_spss <- function(column) {
  get_skimmers.haven_labelled(column)
}

#' Skim codebook
#'
#' Implements the regular functionality of [skimr::skim()] but renames the columns
#' p0, p50, and p100 to min, median, and max respectively for numeric types to
#' keep things consistent across type (and produce a narrower wide table).
#'
#' @param data the dataset to skim
#' @param ... passed to [skimr::skim()]
#'
#' @export
#' @examples
#' skim_codebook(bfi)
skim_codebook <- function(data, ...) {
    skimr::skim_with(
    haven_labelled = haven_labelled_sfl,
    haven_labelled_spss = haven_labelled_sfl,
    numeric = skimr::sfl(
      mean = skimr::get_one_default_skimmer("numeric")$mean,
      sd = skimr::get_one_default_skimmer("numeric")$sd,
      min = skimr::get_one_default_skimmer("numeric")$p0,
      median = skimr::get_one_default_skimmer("numeric")$p50,
      max = skimr::get_one_default_skimmer("numeric")$p100,
      hist = skimr::get_one_default_skimmer("numeric")$hist
    ),
    append = FALSE
  )(data, ...)
}

coerce_skimmed_summary_to_character <- function(df) {
  # Each value is formatted separately, because they belong to different variables.
  # Otherwise, one tiny or huge value would determine the format of all others.
  format_digits <- function(x) {
    x <- as.numeric(x)
    is_small <- !is.na(x) & abs(x) < 1
    x <- ifelse(is_small, signif(x, 2), round(x, 2))
    x <- vapply(x, function(value) {
      is_extreme <- value != 0 && (abs(value) < 1e-4 || abs(value) >= 1e15)
      format(value, digits = 15, scientific = isTRUE(is_extreme))
    }, character(1))
    ifelse(x %in% c("NA", "NaN"), NA_character_, x)
  }
  as_character <- function(x) {
    as.character(x)
  }
  if (exists("POSIXct", df)) {
    df$POSIXct <-
      dplyr::mutate_at(df$POSIXct,
                       dplyr::vars("min", "median", "max"),
                       as_character)
  }
  if (exists("Date", df)) {
    df$Date <-
      dplyr::mutate_at(df$Date,
                       dplyr::vars("min", "median", "max"),
                       as_character)
  }
  if (exists("difftime", df)) {
    df$difftime <-
      dplyr::mutate_at(df$difftime,
                       dplyr::vars("min", "median", "max"),
                       as_character)
  }
  if (exists("ts", df)) {
    df$ts <-
      dplyr::mutate_at(df$ts,
                       dplyr::vars("min", "median", "max"),
                       as_character)
  }
  if (exists("numeric", df)) {
    df$numeric <-
      dplyr::mutate_at(df$numeric,
                       dplyr::vars("min", "median", "max"),
                       format_digits)
  }
  if (exists("character", df)) {
    df$character <-
      dplyr::mutate_at(df$character,
                       dplyr::vars("min", "max"),
                       as_character)
  }
  if (exists("haven_labelled", df)) {
    df$haven_labelled <-
      dplyr::mutate_at(df$haven_labelled,
                       dplyr::vars("min", "median", "max"),
                     format_digits)
  }
  if (exists("haven_labelled_spss", df)) {
    df$haven_labelled_spss <-
      dplyr::mutate_at(df$haven_labelled_spss,
                       dplyr::vars("min", "median", "max"),
                       format_digits)
  }
  class(df) <- "list"
  df
}

skim_to_wide_labelled <- function(x){
  results <- dplyr::bind_rows(
    coerce_skimmed_summary_to_character(
    skimr::partition(skim_codebook(x))
    ), .id = "data_type"
    )
  results <- tibble::as_tibble(results)
  results
}
