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
    rescued <- attributes(df_with_attributes[[var]])
    rescued <- rescued[setdiff(names(rescued), names(attributes(x)))]

    # some attributes only make sense for the same type or number of values, e.g.
    # we cannot turn a character vector back into a factor
    if (is.numeric(unclass(x)) !=
        is.numeric(unclass(df_with_attributes[[var]]))) {
      rescued[c("class", "levels")] <- NULL
    }
    if (length(x) != length(df_with_attributes[[var]])) {
      rescued[c("names", "dim", "dimnames", "tsp")] <- NULL
    }

    if (length(rescued)) {
      attributes(df_no_attributes[[var]]) <- c(attributes(x), rescued)
    }
  }
  df_no_attributes
}
