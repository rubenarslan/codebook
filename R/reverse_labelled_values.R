#' Reverse labelled values
#' reverse the underlying values for a numeric [haven::labelled()] vector while keeping the labels correct
#'
#' @param x a labelled vector
#' @return return the labelled vector with the underlying values having been reversed
#' @export
#' @examples
#' x <- haven::labelled(rep(1:3, each = 3), c(Bad = 1, Good = 5))
#' x
#' reverse_labelled_values(x)
reverse_labelled_values <- function(x) {
  x_name <- deparse_to_string(substitute(x))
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

  if (
    length(valid_values) == 0 ||
    any(replies > max(valid_values) | replies < min(valid_values))) {
    warning(x_name, ": There are values outside the ",
            "labelled range. Reversion will only work if both the minimum ",
            "and maximum of the range are part of the responses.")
  }
  # if only some values have labels (e.g. extremes), make sure we include all
  possible_replies <- union(valid_values, replies)
  if (!is.numeric(possible_replies)) {
    warning(x_name, " is not numeric and cannot be reversed.")
  } else if (length(possible_replies) > 0) {
    # labels have to be reversed like the values, so that they still belong
    # together if the labels are not sorted or not evenly spaced
    pivot <- min(possible_replies) + max(possible_replies)
    x_attributes <- attributes(x)
    x <- unname(vctrs::vec_data(x))
    x[valid] <- pivot - x[valid]
    attributes(x) <- x_attributes
    if (length(values)) {
      values[!is_missing] <- pivot - valid_values
      attributes(x)$labels <- stats::setNames(values, labels)
    }
  }
  x
}
