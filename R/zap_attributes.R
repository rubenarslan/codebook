#' Zap attributes
#'
#' Modelled on [haven::zap_labels()], but more encompassing. By default removes
#' the following attributes:
#' format.spss, format.sas, format.stata, label, labels, na_values, na_range,
#' display_width, haven_meta (the last contains formats and widths in haven 2.6.0
#' and newer). Other attributes, such as factor levels and the class of dates, are
#' kept.
#'
#' If `labels` are zapped, the haven_labelled class is removed too, and
#' user-defined missing values (see [haven::labelled_spss()]) are turned into regular
#' missing values. The labels that formr stores in the attribute `item` are zapped
#' together with `label` and `labels`.
#'
#' @param x the data frame or variable
#' @param attributes character vector of attributes to zap. NULL if everything
#' (including factor levels, classes, etc.) should be zapped
#'
#' @export
#'
#' @examples
#' bfi <- data.frame(matrix(data = rnorm(300), ncol = 3))
#' names(bfi) <- c("bfi_e1", "bfi_e2R", "bfi_e3")
#' attributes(bfi$bfi_e1)$label <- "I am outgoing."
#' attributes(bfi$bfi_e2R)$label <- "I prefer books to people."
#' attributes(bfi$bfi_e3)$label <- "I love to party."
#' bfi$bfi_e <- rowMeans(bfi[, c("bfi_e1", "bfi_e2R", "bfi_e3")])
#' bfi <- detect_scales(bfi, quiet = TRUE) # create attributes
#' str(zap_attributes(bfi, "label"))
#' zap_attributes(bfi$bfi_e) # remembers its items
#' zap_attributes(bfi$bfi_e, attributes = NULL)
zap_attributes <- function(x,
       attributes = c("format.spss", "format.sas", "format.stata",
                      "label", "labels", "na_values", "na_range",
                      "display_width", "haven_meta")) {
  stopifnot(xor(is.null(attributes), is.character(attributes)))
  UseMethod("zap_attributes", x)
}

# A default in the generic does not apply to its methods, so they have to refer to it
#' @export
zap_attributes.default <- function(x,
                              attributes = formals(zap_attributes)$attributes) {
  attributes <- eval(attributes)
  if (is.null(attributes)) {
    x <- zap_labelled(x)
    attributes(x) <- NULL
  } else {
    if ("labels" %in% attributes) {
      x <- zap_labelled(x)
    }
    # formr also keeps the labels together with other information on the item
    in_item <- c(if ("label" %in% attributes) c("label", "label_parsed"),
                 if ("labels" %in% attributes) "choices")
    for (label in intersect(in_item, names(attr(x, "item", exact = TRUE)))) {
      attributes(x)$item[[label]] <- NULL
    }
    # formats and widths are part of haven_meta in haven 2.6.0 and newer
    if (!is.null(attr(x, "haven_meta", exact = TRUE)) &&
        !"haven_meta" %in% attributes) {
      unpacked <- unpack_haven_meta(attributes(x))
      if (any(setdiff(attributes, names(attributes(x))) %in% names(unpacked))) {
        attributes(x) <- unpacked
      }
    }
    for (i in seq_along(attributes)) {
      attributes(x)[ attributes[i] ] <- NULL
    }
  }
  x
}

#' @export
zap_attributes.data.frame <- function(x,
                              attributes = formals(zap_attributes)$attributes) {
  x[] <- lapply(x, zap_attributes, eval(attributes))
  x
}



#' Zap labelled class
#'
#' Modelled on [haven::zap_labels()], zaps labelled class (not other attributes).
#' Like there, user-defined missing values (see [haven::labelled_spss()]) are turned
#' into regular missing values, because they would be mistaken for valid values
#' without this class.
#'
#' @param x the data frame or variable
#' @export
zap_labelled <- function(x) {
  UseMethod("zap_labelled", x)
}

#' @export
zap_labelled.data.frame <- function(x) {
  x[] <- lapply(x, zap_labelled)
  x
}

#' @export
zap_labelled.haven_labelled <- function(x) {
  if (inherits(x, "haven_labelled")) {
    unclass(x)
  } else {
    x
  }
}

#' @export
zap_labelled.haven_labelled_spss <- function(x) {
  user_defined <- is_user_defined_missing(vctrs::vec_data(x), x)
  x <- unclass(x)
  x[user_defined] <- NA
  x
}

#' @export
zap_labelled.default <- function(x) {
  x
}

