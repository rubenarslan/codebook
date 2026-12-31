#' Derive a likert object from items
#'
#' Pass a data.frame containing several items composing one scale, get a
#' [likert::likert()] object, which you can plot.
#' Intelligently makes use of labels and value labels if present. If some items were
#' reversed (see [reverse_labelled_values()]), the plot shows the original responses.
#'
#' @param items a data frame of items composing one scale
#' @return a [likert::likert()] object or `NULL`, if there are fewer than two different
#'   responses
#'
#' @export
#' @examples
#' data("bfi", package = "codebook")
#' open_items <- paste0("BFIK_open_",1:4)
#' suppressWarnings(graphics::plot(likert_from_items(bfi[, open_items])))
likert_from_items <- function(items) {
  if (!methods::is(items, "data.frame") || ncol(items) < 1) {
    stop("The items argument has to be a data frame.")
  }
  item_labels <- lapply(items, attr, "label", exact = TRUE)
  items[] <- lapply(items, zap_missing_and_labels)

  # likert() requires that all items have the same levels, even if some responses
  # were never given or some items have (more) value labels. It takes the names of
  # the responses from the first item.
  if (any(vapply(items, is.factor, logical(1)))) {
    items[] <- lapply(items, to_factor)
    all_levels <- unique(unlist(lapply(items, levels)))
    items[] <- lapply(items, factor, levels = all_levels)
  } else {
    items <- align_responses(items)
  }
  if (nlevels(items[[1]]) < 2) {
    return(NULL)
  }

  has_item_label <- lengths(item_labels) > 0
  names(items)[has_item_label] <- stringr::str_wrap(
    paste0(vapply(item_labels[has_item_label], paste, character(1),
                  collapse = " "),
           " [", names(items)[has_item_label], "]"),
    width = 50)

  likert::likert(as.data.frame(items))
}

# Turn labelled items into factors with the same levels. After reversing an item, the
# lowest value might mean "strongly agree", although it means "strongly disagree" for
# the others. Such items are turned around, so that we show what people responded.
align_responses <- function(items) {
  values <- lapply(items, vctrs::vec_data)
  value_labels <- lapply(items, function(item) {
    labels <- attr(item, "labels", exact = TRUE)
    # some files only have text for the ends of a scale and "" for the rest
    labels[!names(labels) %in% c("", NA)]
  })

  has_labels <- lengths(value_labels) > 0
  # by convention, the names of reversed items end in R
  is_reversed <- stringr::str_detect(names(items), "R$")
  reference <- c(which(has_labels & !is_reversed), which(has_labels))[1]
  for (i in setdiff(which(has_labels), reference)) {
    pivot <- find_pivot(value_labels[[i]], value_labels[[reference]])
    if (!is.null(pivot)) {
      values[[i]] <- pivot - values[[i]]
      value_labels[[i]][] <- pivot - value_labels[[i]]
    }
  }

  all_values <- add_unused_responses(unlist(values),
                                     unlist(lapply(value_labels, unname)))
  labels <- data.frame(
    value = as.character(unlist(lapply(value_labels, unname))),
    label = as.character(unlist(lapply(value_labels, names))),
    stringsAsFactors = FALSE)
  labels <- unique(labels)
  level_names <- as.character(all_values)
  if (!any(duplicated(labels$value))) {
    is_labelled <- match(level_names, labels$value)
    level_names <- ifelse(is.na(is_labelled), level_names,
                          stringr::str_wrap(labels$label[is_labelled], width = 15))
    # identical labels for different values would be merged
    dupes <- duplicated(level_names)
    level_names[dupes] <- paste0(level_names[dupes], " [", all_values[dupes], "]")
  } # else: items have different labels for the same value, so none fits all

  items[] <- lapply(values, factor, levels = all_values, labels = level_names)
  items
}

# All values and labels, including responses that nobody gave, if we can tell that there
# are any. Without them, the plot would not be centred on the middle of the scale.
add_unused_responses <- function(values, labels) {
  all_values <- sort(unique(c(values, labels)))
  if (!is.numeric(all_values) || length(all_values) < 2 ||
      !isTRUE(all(all_values %% 1 == 0)) || diff(range(all_values)) > 10 ||
      all(all_values %in% labels)) { # e.g. only every second value is an option
    return(all_values)
  }
  only_ends_labelled <- setequal(labels, range(all_values))
  # larger gaps are probably intended, e.g. before 9 for no answer
  if (only_ends_labelled || max(diff(all_values)) <= 2) {
    all_values <- seq(min(all_values), max(all_values))
  }
  all_values
}

# If two items have the same labels in reverse order, the sum of the values with the
# same label is constant
find_pivot <- function(labels, reference) {
  shared <- intersect(names(labels), names(reference))
  if (length(shared) < 2 || !is.numeric(labels) || !is.numeric(reference) ||
      all(labels[shared] == reference[shared])) {
    return(NULL)
  }
  pivot <- unique(unname(labels[shared] + reference[shared]))
  if (length(pivot) == 1) pivot
}

# haven::zap_missing() keeps the labels of user-defined missing values
zap_missing_and_labels <- function(x) {
  labels <- attr(x, "labels", exact = TRUE)
  keep <- !is.na(labels) & !is_user_defined_missing(labels, x)
  x <- haven::zap_missing(x)
  if (!is.null(labels)) {
    attr(x, "labels") <- labels[keep]
  }
  x
}

#' Plot labelled vector
#'
#' Plot a labelled vector, making use of the variable name, label and value
#' labels to make the plot more readable. This function also works for other
#' vectors, but provides little benefit.
#'
#' @param item a vector
#' @param item_name item name, defaults to name of first argument
#' @param wrap_at the subtitle (the label) will be wrapped at this number of characters
#' @param go_vertical defaults to FALSE. Whether to show choices on the Y axis instead.
#' @param trans defaults to "identity" passed to [ggplot2::scale_x_continuous()]
#' @param x_axis_label defaults to "values"
#'
#' @export
#' @examples
#' data("bfi", package = "codebook")
#' plot_labelled(bfi$BFIK_open_1)
plot_labelled <- function(item, item_name = NULL,
                          wrap_at = 70, go_vertical = FALSE,
                          trans = "identity",
                          x_axis_label = "values") {
  wrap_at_ticks <- ceiling(wrap_at * 0.21)
  if (is.null(item_name)) {
    item_name <- deparse_to_string(substitute(item), fallback = "item")
  }

  choices <- attributes(item)[["labels"]]
  item_label <- attributes(item)[["label"]]
  if (is.null(item_label)) {
    item_label <- ""
  } else {
    item_label <- stringr::str_wrap(item_label, width = wrap_at)
  }

  item_nomiss <- zap_missing_and_labels(item)
  nonmissing_unique_values <- length(unique(item_nomiss[!is.na(item_nomiss)]))
  nonmissing_choices <- attributes(item_nomiss)[["labels"]]

  if (all(is.na(item_nomiss))) {
    if (length(choices)) {
      item <- to_factor(item, "both")
    } else if (is.double(item)) {
      # tells apart different kinds of missing values
      item <- factor(trimws(haven::format_tagged_na(vctrs::vec_data(item))))
    } else {
      item <- factor(item, exclude = NULL)
    }
  } else if (is.numeric(item) && !any(is.finite(as.numeric(item_nomiss)))) {
    # infinite values can't be shown on a continuous axis
    item <- factor(as.numeric(item_nomiss))
  }

  # possible inputs
  # * lbl+dbl -> continuous x axis with binning
  #   * without labelled missing values -> can't put on same x axis
  #   * with labelled missing values -> can't put on same x axis
  # * lbl+chr -> discrete x axis
  #    * with our without labelled missing values -> can all go on same x axis
  # * chr -> discrete
  # * factor -> discrete
  # * double/integer -> continuous, with binning

  if (has_labels(item)) {
    # for labelled values, make labels look proper
    label_how <- "both"
    if (length(choices)) {
      # wrap
      names(nonmissing_choices) <-
        stringr::str_wrap(names(nonmissing_choices), wrap_at_ticks)
      choices <- attributes(item)[["labels"]]

      # don't duplicate [1]/1: in front
      if (length(nonmissing_choices) && all(stringr::str_match(
        names(stats::na.omit(choices)), "\\[?([0-9-]+)(\\]|:)")[, 2] ==
        stats::na.omit(choices), na.rm = TRUE)) {
        label_how <- "default"
      }
    }


    type <- typeof(item)
    if (type == "double" || type == "integer") {
      item_nomiss <- haven::zap_labels(item_nomiss)
      unique_values <- unique(as.vector(item_nomiss[!is.na(item_nomiss)]))

      # are ALL values labelled?
      if (all(unique_values %in% nonmissing_choices)) {
        dist_plot <- ggplot2::ggplot(mapping = ggplot2::aes(x = item_nomiss)) +
          ggplot2::geom_bar(na.rm = TRUE) +
          ggplot2::scale_x_continuous(x_axis_label, breaks = nonmissing_choices,
                                    labels = names(nonmissing_choices),
                                    trans = trans) +
          ggplot2::expand_limits(x = range(nonmissing_choices))
      } else {
        if (nonmissing_unique_values <= 10) {
          breaks <- sort(unique_values)
          names(breaks) <- breaks
          breaks <- c(nonmissing_choices, breaks)
          breaks <- breaks[!duplicated(breaks)]
        } else {
          rng <- range(item_nomiss, na.rm = TRUE)
          breaks <- labeling::extended(rng[1], rng[2],  5, only.loose = FALSE)
          names(breaks) <- breaks
          breaks <- c(nonmissing_choices, breaks)
          breaks <- breaks[!duplicated(breaks)]
        }
        dist_plot <- ggplot2::ggplot(mapping = ggplot2::aes(x = item_nomiss)) +
          bars_or_histogram(item_nomiss) +
          ggplot2::scale_x_continuous(x_axis_label, breaks = breaks,
                                      labels = names(breaks), trans = trans) +
          ggplot2::expand_limits(x = range(breaks))
      }
    } else if (type == "character") {
      if (any(names(choices) != choices)) {
        label_how <- "both"
      }
      if (length(choices)) {
        item <- to_factor(item, levels = label_how)
      }

      item <- stringr::str_wrap(as.character(item), wrap_at_ticks)

      dist_plot <- ggplot2::ggplot(mapping = ggplot2::aes(x = item)) +
        ggplot2::geom_bar() +
        ggplot2::xlab(x_axis_label)
    }
  } else if (is.factor(item)) {
    levels(item) <- stringr::str_wrap(levels(item), 15)

    dist_plot <- ggplot2::ggplot(mapping = ggplot2::aes(x = item)) +
      ggplot2::geom_bar() +
      ggplot2::xlab(x_axis_label) +
      ggplot2::expand_limits(x = levels(item))
  } else if (is.character(item)) {
    item <- stringr::str_wrap(as.character(item), wrap_at_ticks)

    dist_plot <- ggplot2::ggplot(mapping = ggplot2::aes(x = item)) +
      ggplot2::geom_bar() +
      ggplot2::xlab(x_axis_label)
  } else if (is.numeric(item)) {
    dist_plot <- ggplot2::ggplot(mapping = ggplot2::aes(x = item_nomiss)) +
      bars_or_histogram(item_nomiss) +
      ggplot2::scale_x_continuous(x_axis_label, trans = trans)
  } else {
    dist_plot <- ggplot2::ggplot(mapping = ggplot2::aes(x = item)) +
      ggplot2::geom_bar() +
      ggplot2::xlab(x_axis_label)
  }


  if ( go_vertical ) {
    dist_plot <- dist_plot + ggplot2::coord_flip()
  }

  dist_plot +
    ggplot2::ggtitle(item_name,
                     subtitle = item_label)
}

# One bar per value for discrete numbers, a histogram for continuous numbers. If
# there are few, but tightly spaced values, the bars would be too thin to be seen.
bars_or_histogram <- function(x) {
  x <- as.numeric(sort(unique(as.vector(x))))
  x <- x[is.finite(x)]
  few_values <- length(x) < 40
  if (few_values && length(x) > 1) {
    few_values <- (max(x) - min(x)) / min(diff(x)) <= 100
  }
  if (few_values) {
    ggplot2::geom_bar(na.rm = TRUE)
  } else {
    ggplot2::geom_histogram(bins = 30, na.rm = TRUE)
  }
}
