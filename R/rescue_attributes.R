#' Rescue lost attributes
#'
#' You can use this function if some of your items have lost their attributes during wrangling
#' Variables have to have the same name (Duh) and no attributes should be overwritten.
#' But use with care. Similar to [labelled::copy_labels()].
#'
#'
#' @param df_no_attributes the data frame with missing attributes
#' @param df_with_attributes the data frame from which you want to restore attributes
#'
#' @export
#'
rescue_attributes <- function(df_no_attributes, df_with_attributes) {
  for (var in intersect(names(df_no_attributes), names(df_with_attributes))) {
    x <- df_no_attributes[[var]]
    original <- df_with_attributes[[var]]
    rescued <- attributes(original)
    rescued <- rescued[setdiff(names(rescued), names(attributes(x)))]

    # some attributes only make sense for the same type or number of values, e.g.
    # we cannot turn a character vector back into a factor
    if (any(c("class", "levels") %in% names(rescued))) {
      x <- match_type(x, original)
      if (typeof(x) != typeof(original) ||
          inherits(original, "integer64") || # are stored as different numbers
          (is.factor(original) && !all(x %in% c(NA, seq_along(levels(original)))))
          ) {
        rescued[c("class", "levels")] <- NULL
      }
    }
    if (length(x) != length(original)) {
      rescued[c("names", "dim", "dimnames", "tsp")] <- NULL
    }

    if (length(rescued)) {
      attributes(x) <- c(attributes(x), rescued)
      df_no_attributes[[var]] <- x
    }
  }
  df_no_attributes
}

# Numbers often change their type (e.g. when they are read from a CSV file), and
# empty variables always do. Restore the type, if this doesn't change any values.
match_type <- function(x, original) {
  same_kind <- is.numeric(unclass(x)) && is.numeric(unclass(original))
  if (typeof(x) != typeof(original) && !is.object(x) &&
      is.atomic(original) && (same_kind || all(is.na(x)))) {
    converted <- x
    suppressWarnings(storage.mode(converted) <- typeof(original))
    if (all(is.na(x)) || identical(as.numeric(converted), as.numeric(x))) {
      return(converted)
    }
  }
  x
}
