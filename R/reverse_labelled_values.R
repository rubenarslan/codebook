#' Reverse labelled values
#' reverse the underlying values for a numeric [haven::labelled()] vector while keeping the labels correct
#'
#' If there is a label for each value from the lowest to the highest, and the responses
#' don't continue directly below or above, other values (e.g. 99) are not reversed.
#' Otherwise, the lowest and the highest value have to be part of
#' the labels or the responses. Missing values, including user-defined missing values
#' ([haven::labelled_spss()]), are not reversed.
#'
#' @param x a labelled vector
#' @return return the labelled vector with the underlying values having been reversed
#' @export
#' @examples
#' x <- haven::labelled(rep(1:3, each = 3), c(Bad = 1, Good = 5))
#' x
#' reverse_labelled_values(x)
reverse_labelled_values <- function(x) {
  x_name <- deparse_to_string(substitute(x), fallback = "x")
  labels <- attributes(x)$labels
  values <- unname(labels)
  labels <- names(labels)
  if (is.factor(x) && is.null(labels) && !is.null(attributes(x)$levels)) {
    warning("Turning a factor into a labelled numeric vector")
    values <- seq_len(length(attributes(x)$levels))
    labels <- attributes(x)$levels
    variable_label <- attr(x, "label", exact = TRUE)
    x <- as.integer(x)
    attr(x, "label") <- variable_label
  }
  # neither missing values nor user-defined missing values (SPSS) are reversed
  is_missing <- is.na(values) | is_user_defined_missing(values, x)
  valid_values <- values[!is_missing]
  valid <- !is.na(x)
  replies <- unique(unname(vctrs::vec_data(x)[valid]))

  # if only some values have labels (e.g. extremes), make sure we include all
  possible_replies <- union(valid_values, replies)
  if (!is.numeric(possible_replies)) {
    warning(x_name, " is not numeric and cannot be reversed.")
    return(x)
  }

  is_outside <- length(valid_values) == 0 ||
    any(replies > max(valid_values) | replies < min(valid_values))
  if (length(valid_values) > 1 && isTRUE(all(valid_values %% 1 == 0)) &&
      length(unique(valid_values)) ==
        max(valid_values) - min(valid_values) + 1 &&
      !any(replies %in% c(min(valid_values) - 1, max(valid_values) + 1))) {
    # The labels tell us all possible values, unless the responses continue where the
    # labels end. Others (e.g. 9 or 99 for no answer) are mistakes and must not affect
    # how we reverse the rest.
    possible_replies <- valid_values
    if (is_outside) {
      warning(x_name, ": There are values outside the labelled range. They were ",
              "not reversed.")
    }
  } else if (is_outside) {
    warning(x_name, ": There are values outside the ",
            "labelled range. Reversion will only work if both the minimum ",
            "and maximum of the range are part of the responses.")
  }
  if (length(possible_replies) == 0) {
    return(x)
  }

  # labels have to be reversed like the values, so that they still belong
  # together if the labels are not sorted or not evenly spaced
  pivot <- min(possible_replies) + max(possible_replies)
  if (any(is_user_defined_missing(pivot - possible_replies, x))) {
    warning(x_name, " cannot be reversed, because valid values would be turned ",
            "into values that are defined as missing.")
    return(x)
  }

  x_attributes <- attributes(x)
  x <- unname(vctrs::vec_data(x))
  valid <- valid & x >= min(possible_replies) & x <= max(possible_replies)
  x[which(valid)] <- pivot - x[which(valid)]
  attributes(x) <- x_attributes
  if (length(values)) {
    values[!is_missing] <- pivot - valid_values
    attributes(x)$labels <- stats::setNames(values, labels)
  }
  x
}
