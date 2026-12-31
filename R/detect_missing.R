#' Detect missing values
#'
#' SPSS users frequently label their missing values, but don't set them as missing.
#' This function will rectify that for negative values and for the values 99 and 999 (only if they're 5*MAD away from the median).
#' Using different settings, you can also easily tag other missing values.
#'
#' @param data the data frame with labelled missing values
#' @param only_labelled don't set values to missing if there's no label for them
#' @param negative_values_are_missing by default we label negative values as missing
#' @param ninety_nine_problems SPSS users often store values as 99/999, should we do this for values with 5*MAD of the median
#' @param learn_from_labels if there are labels for missing values of the form `[-1] no answer`, set -1 in the data to the corresponding tagged missing
#' @param missing also set these values to missing (or enforce for 99/999 within 5*MAD)
#' @param non_missing don't set these values to missing
#' @param vars only edit these variables
#' @param use_labelled_spss the labelled_spss class has a few drawbacks. Since R can't store missing values like -1 and 99, we're replacing them with letters unless this option is enabled. If you prefer to keep your -1 etc, turn this on.
#' @param coerce_integer_to_double By default, missing values in the columns of integers are not labelled, because it's not technically possible. Let this parameter be `TRUE` if you want to automatically coerce integer columns into double to be able to label the missing values.
#' @param verbose defaults to FALSE, if set to true, the function lets you know where and how it found potential missing values
#'
#' @export
#'
detect_missing <- function(data, only_labelled = TRUE,
                                    negative_values_are_missing = TRUE,
                                    ninety_nine_problems = TRUE,
                                    learn_from_labels = TRUE,
                                    missing = c(), non_missing = c(),
                                    vars = names(data),
                                    use_labelled_spss = FALSE,
                                    coerce_integer_to_double = FALSE,
                                    verbose = FALSE) {

  message_missing <- function(new_values, reason, var) {
    if (verbose && length(new_values) > 0) {
     message(length(new_values), " potential missing values were identified in variable '", var, "'",
            " by ", reason, " [", paste0(new_values, collapse = ", "), "]")
    }
  }
  for (i in seq_along(vars)) {
    var <- vars[i]
    if (can_have_missing_codes(data[[ var ]])) {

      labels <- attributes(data[[var]])$labels
      # comparisons don't work for all labelled_spss vectors
      raw_values <- as.vector(vctrs::vec_data(data[[var]]))

      # values that were already defined as missing (e.g. in SPSS) stay missing
      user_defined <- setdiff(user_defined_missing(data[[var]],
                                          only_declared = use_labelled_spss),
                              non_missing)
      message_missing(user_defined, "looking for user-defined missing values",
                      var)

      # negative values
      potential_missing_values <- c()
      if (negative_values_are_missing) {
        # negative values in the data
        negative_in_data <- unique(raw_values[which(raw_values < 0)])
        potential_missing_values <- negative_in_data
        message_missing(negative_in_data, "finding negative values in data", var)
        # negative values in the labels
        negative_in_labels <- unname(labels[labels<0])
        message_missing(negative_in_labels,
                        "finding negative values in value labels", var)
        potential_missing_values <- c(potential_missing_values,
                                      negative_in_labels)
      }

      if (learn_from_labels && length(labels)) {
        numeric_representations <- as.numeric(
          stringr::str_match(names(labels), "\\[([0-9-]+)\\]")[, 2])
        potentially_untagged <- numeric_representations[is.na(labels)]
        potential_tags <- labels[is.na(labels)]

        message_missing(potentially_untagged,
                        "looking for tagged missing values in labels that have
 a number in [] in the label", var)

        if (is.double(data[[var]]) && !all(is.na(haven::na_tag(data[[var]]))) &&
            length(intersect(potentially_untagged, raw_values))) {
          warning("Missing values were already tagged in ", var, ". Although",
                  "there were further potential missing values as indicated by",
                  "missing labels, this was not changed.")
        } else {
          for (e in seq_along(potentially_untagged)) {
            pot <- potentially_untagged[e]
            data[[var]][which(raw_values == pot)] <- potential_tags[e]
          }
          raw_values <- as.vector(vctrs::vec_data(data[[var]]))
        }
      }

      # classic SPSS missing values only if they are far out of real data range
      # can be turned off using non_missing or ninety_nine_problems
      if (ninety_nine_problems) {
        valid_values <- raw_values[!is.na(data[[var]])]
        upper_limit <- stats::median(valid_values) +
          stats::mad(valid_values) * 5
        if (length(valid_values) && upper_limit < 99) {
          message_missing(99,
                          "looking for value 99 (outside 5*MAD of the median)", var)

          potential_missing_values <- c(potential_missing_values, 99)
        }
        if (length(valid_values) && upper_limit < 999) {
          message_missing(999,
                          "looking for value 999 (outside 5*MAD of the median)", var)
          potential_missing_values <- c(potential_missing_values, 999)
        }
      }
      potential_missing_values <- union(
        setdiff(potential_missing_values, non_missing),
        missing)

      if (is.integer(data[[var]]) && length(user_defined) > 0 &&
          !use_labelled_spss && !coerce_integer_to_double) {
        # would lose the information about missing values
        warning("Cannot label missings for integers in variable ",
                var, ". Set coerce_integer_to_double = TRUE if you want ",
                "to label misssings for integers.")
        next
      }

      if ((!only_labelled || has_labels(data[[var]])) &&
          length(c(potential_missing_values, user_defined)) > 0) {

        # keep only potential_missing_values that have labels
        if (only_labelled) {
          potential_missing_values <- potential_missing_values[
            potential_missing_values %in% labels]
          # add labelled missing_values that don't exist for completeness
          potential_missing_values <- union(potential_missing_values,
            setdiff(labels[is.na(labels)], raw_values))

          if (verbose) {
            message("Because you chose to only tag missing values with defined",
                  " labels, only the following values were considered in ",var,
                  ": ", " [", paste0(potential_missing_values, collapse = ", "),
                  "]")
          }
        }

        potential_missing_values <- sort(union(potential_missing_values,
                                               user_defined))
        with_tagged_na <- raw_values
        free_na_tags <- letters
        # tags that were used for a label, but not in the data, are not free either
        for (used in list(raw_values, labels)) {
          if (is.double(used)) {
            free_na_tags <- setdiff(free_na_tags, haven::na_tag(used))
          }
        }
        if (!use_labelled_spss &&
            length(potential_missing_values) > length(free_na_tags)) {
          # e.g. a range of SPSS missing values
          warning("There are too many different missing values in ", var,
                  ". Only ", length(free_na_tags), " can be told apart.")
          has_label <- potential_missing_values %in% labels
          potential_missing_values <- potential_missing_values[order(!has_label)]
        }

        for (i in seq_along(potential_missing_values)) {
          miss <- potential_missing_values[i]

          if (!use_labelled_spss &&
              !all(potential_missing_values %in% free_na_tags)) {
            new_miss <- free_na_tags[i]
          } else {
            new_miss <- potential_missing_values[i]
          }
          that_label <- which(labels == miss)

          if (i ==1 && !coerce_integer_to_double && is.integer(data[[var]])) {
            warning("Cannot label missings for integers in variable ",
                    var, ". Set coerce_integer_to_double = TRUE if you want ",
                    "to label misssings for integers.")
          }

          if (!use_labelled_spss &&
              (coerce_integer_to_double || is.double(data[[var]]))) {
            if (any(raw_values == miss, na.rm = TRUE)) {
              with_tagged_na[which(raw_values == miss)] <-
                haven::tagged_na(new_miss)
            }
            if (length(that_label)) {
              labels[that_label] <- haven::tagged_na(new_miss)
              if (!is.na(names(labels)[that_label]) &&
                  !stringr::str_detect(names(labels)[that_label],
                                       "\\[?([0-9-]+)\\]?")) {
                names(labels)[that_label] <- paste0("[",
                                      potential_missing_values[i],
                                          "] ", names(labels)[that_label])
              }
            }
          }
        }
        if (use_labelled_spss) {
          labels <- attributes(data[[var]])$labels
          if (is.null(labels) && length(potential_missing_values) > 0) {
            labels <- potential_missing_values
            names(labels) <- rep("autodetected unlabelled missing",
                                 length(labels))
          }
          attribs_old <- attributes(data[[var]])
          data[[var]] <- haven::labelled_spss(data[[var]],
                                 label = attr(data[[var]], "label", TRUE),
                                 labels = labels,
                                 na_values = potential_missing_values,
                                 na_range = attr(data[[var]], "na_range", TRUE)
                                 )
          lost_attrs <- setdiff(names(attribs_old),
                                names(attributes(data[[var]])))
          attributes(data[[var]])[lost_attrs] <- attribs_old[lost_attrs]
        } else if (haven::is.labelled(data[[var]])) {
            attribs_old <- attributes(data[[var]])
            if (is.double(labels)) {
              storage.mode(with_tagged_na) <- "double"
            }
            data[[var]] <- haven::labelled(with_tagged_na,
                                  label = attr(data[[var]], "label", TRUE),
                                  labels = labels
                                  )
            # user-defined missing values have been turned into tagged NAs
            lost_attrs <- setdiff(names(attribs_old),
                                  c(names(attributes(data[[var]])),
                                    "na_values", "na_range"))
            attributes(data[[var]])[lost_attrs] <- attribs_old[lost_attrs]
        } else {
          attributes(with_tagged_na) <- attributes(data[[var]])
          if (!is.null(labels)) {
            attributes(with_tagged_na)$labels <- labels
          }
          data[[var]] <- with_tagged_na
        }
      }
    }
  }
  data
}

#' @describeIn detect_missing Deprecated version
#' @param only_labelled_missings passed to [detect_missing()]
#' @param ... passed to [detect_missing()]
#' @export
detect_missings <- function(data, only_labelled_missings = TRUE,
                           ...) {
  .Deprecated("detect_missing", package = "codebook", msg =
                "We renamed this function so as not to incorrectly pluralise
the word 'missing'.")
  detect_missing(data, only_labelled = only_labelled_missings, ...)
}

# Only plain numbers can have missing codes, but is.numeric() is also TRUE for
# others (e.g. lubridate periods). 64-bit integers can't be turned into tagged NAs.
can_have_missing_codes <- function(x) {
  is.numeric(x) && !isS4(x) && !inherits(x, "integer64") &&
    is.atomic(vctrs::vec_data(x)) && any(!is.na(x))
}

# Is a value defined as missing by the labelled_spss vector x?
is_user_defined_missing <- function(values, x) {
  is_missing <- rep(FALSE, length(values))
  if (inherits(x, "haven_labelled_spss")) {
    is_missing <- values %in% attr(x, "na_values", exact = TRUE)
    na_range <- attr(x, "na_range", exact = TRUE)
    if (!is.null(na_range)) {
      is_missing <- is_missing |
        (!is.na(values) & values >= na_range[1] & values <= na_range[2])
    }
  }
  is_missing
}

# All values that a labelled_spss vector x defines as missing, unless
# only_declared = TRUE including those in the data and labels that are in na_range
user_defined_missing <- function(x, only_declared = FALSE) {
  if (!inherits(x, "haven_labelled_spss")) {
    return(NULL)
  }
  values <- attr(x, "na_values", exact = TRUE)
  if (!only_declared) {
    candidates <- unique(c(unname(attr(x, "labels", exact = TRUE)),
                           unname(vctrs::vec_data(x))))
    values <- union(values, candidates[is_user_defined_missing(candidates, x)])
  }
  values
}
