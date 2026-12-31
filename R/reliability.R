#' Compute reliabilities
#'
#' If you pass the object resulting from a call to formr_results to this function, it will compute reliabilities for each scale.
#' Internally, each reliability computation is passed to a [future::future()].
#' If you are calculating multilevel reliabilities, it may be worthwhile to
#' parallelise this operation using [future::plan()].
#' If you don't plan on any complicated parallelisation, you probably do not
#' need to call this function directly, but can rely on it being automatically
#' called during codebook generation.
#' If you do plan to do that, you can pass the results of this operation to the codebook function.
#'
#' Retest reliabilities (`survey_repetition = "repeated_once"`) are the correlation
#' between the first and the second time that somebody, as identified by the variable
#' `session`, responded. If there is a variable `ended`, only rows of people who
#' finished the survey are used. If there is a variable `created`, it determines the
#' order, otherwise the order of the rows does.
#'
#' @param results a formr results table with attributes set on items and scales
#' @param survey_repetition defaults to "single". Can also be "repeated_once" or "repeated_many"
#' @param use_psych deprecated. Previously allowed switching to the rosetta
#'   package, which has been archived. Now only psych is supported.
#'
#' @export
#' @examples
#' data("bfi", package = "codebook")
#' bfi <- bfi %>% dplyr::select(dplyr::starts_with("BFIK_agree"))
#' reliabilities <- compute_reliabilities(bfi)

compute_reliabilities <- function(results, survey_repetition = "single",
                                  use_psych = TRUE) {
  `%<-%` <- future::`%<-%`
  `%seed%` <- future::`%seed%`

  vars <- names(results)
  reliabilities <- new.env()

  for (i in seq_along(vars)) {
    var <- vars[i]
    scale_info <- attributes(results[[var]])
    if (!is.null(scale_info) && exists("scale_item_names", scale_info)) {
      reliabilities[[ var ]] %<-% {
        id_vars <- c("session", "created", "ended")
        id_vars <- intersect(id_vars, vars)
        scale_info$scale_item_names <- unname(scale_info$scale_item_names)
        items <- dplyr::select(results,
                               !!!id_vars,
                               !!var,
                               !!!scale_info$scale_item_names)
        # e.g. 99 in SPSS, would otherwise be treated like a response
        items <- haven::zap_missing(items)

        tryCatch({
          compute_appropriate_reliability(var, scale_info,
                                          items,
                                          survey_repetition, ci = TRUE,
                        give_me_alpha_even_if_its_strictly_inferior = use_psych)
        }, error = function(e) {
          tryCatch({
            warning("Reliability CIs could not be computed for ", var)
            warning(conditionMessage(e))
            compute_appropriate_reliability(var, scale_info,
                                          items,
                                          survey_repetition, ci = FALSE,
                        give_me_alpha_even_if_its_strictly_inferior = use_psych)
          }, error = function(e) {
            warning("Reliability could not be computed for ", var)
            warning(conditionMessage(e))
            NULL
          })

        })
      } %seed% TRUE
    }
  }
  as.list(reliabilities)
}


compute_appropriate_reliability <- function(scale_name, scale_info,
                                            results, survey_repetition,
                                            ci = TRUE,
  give_me_alpha_even_if_its_strictly_inferior = TRUE) {
  scale_item_names <- scale_info$scale_item_names
  if (!give_me_alpha_even_if_its_strictly_inferior) {
    warning("The rosetta package has been archived from CRAN. ",
            "Falling back to psych::alpha for reliability computation.",
            call. = FALSE)
  }
  internal_consistency <- function(data, scale_name) {
    if (!requireNamespace("psych", quietly = TRUE)) {
      stop("Package \"psych\" needed to compute reliabilites.",
           call. = FALSE)
    }
    psych::alpha(as.data.frame(data),
                 title = scale_name, check.keys = FALSE)
  }

  if (survey_repetition == 'single') {
      list(
        internal_consistency =
          internal_consistency(results[, scale_item_names], scale_name)
      )
  } else if (survey_repetition == 'repeated_once') {
    id_vars <- c("session")
    if ( !all(id_vars %in% names(results))) {
      stop("For now, the variable session has to index the user ID and earlier ",
           "rows need to reflect the earlier measurement occasion, so that ",
           "retest statistics can be computed")
    }
    # unfinished rows are not a measurement occasion, e.g. if somebody started,
    # but then only responded on the next day
    results <- results[!is.na(results$session), ]
    if (exists("ended", results) && !all(is.na(results$ended))) {
      results <- results[!is.na(results$ended), ]
    }
    if (exists("created", results)) {
      results <- results[order(results$created), ]
    }
    if (any(table(as.character(results$session)) > 2)) {
      warning("Some users responded more than twice. Only the first two ",
              "responses are used for the retest reliability of ", scale_name)
    }
    # match users, so that we correlate the responses of the same person, even if
    # the order of users differs or some users responded only once
    t1 <- which(!duplicated(results$session))
    t2 <- which(duplicated(results$session))
    t2 <- t2[match(results$session[t1], results$session[t2])]
    t1_items <- as.data.frame(results)[t1, scale_item_names, drop = FALSE]
    t2_items <- as.data.frame(results)[t2, scale_item_names, drop = FALSE]

    list(
      internal_consistency_T1 =
        internal_consistency(t1_items, paste( scale_name, "Time 1")),
      internal_consistency_T2 =
        internal_consistency(t2_items[!is.na(t2), , drop = FALSE],
                             paste( scale_name, "Time 2")),
      retest_reliability = stats::cor.test(
        rowMeans(t1_items, na.rm = T), rowMeans(t2_items, na.rm = T))
    )
  } else if (survey_repetition == 'repeated_many') {
    if (!requireNamespace("psych", quietly = TRUE)) {
      warning("Package \"psych\" needed to compute multilevel reliabilites.",
           call. = FALSE)
      return(NULL)
    }
    id_vars <- c("session", "created")
    if ( !all(id_vars %in% names(results))) {
      stop("For now, the variables session and created have to be defined for ",
           "multilevel reliability computation to work.")
    }
    long_rel <- tidyr::gather(dplyr::select(dplyr::mutate(
      dplyr::group_by(results, .data$session),
      day_number = as.numeric(.data$created - min(.data$created), unit = 'days')
      ), "session", "day_number",
      !!!scale_item_names ),
      "variable", "value", -"session", -"day_number")

    list(
      multilevel_reliability =
        psych::multilevel.reliability(long_rel, "session", "day_number",
           lme = FALSE, lmer = TRUE, items = "variable", values = "value",
           long = TRUE, aov = FALSE)
    )
  }
}

#' Briefly summarise available reliability results
#'
#' One-line summary
#'
#' @param rels the result of a call to compute_reliabilities
#'
#' @keywords internal
#' @examples
#' \dontrun{
#' data("bfi", package = "codebook")
#' bfi <- bfi %>% dplyr::select(dplyr::starts_with("BFIK_agree"))
#' reliabilities <- compute_reliabilities(bfi)
#' pull_reliability(reliabilities$BFIK_agree)
#' }
pull_reliability <- function(rels) {
  if (length(rels) == 0) {
    "Not computed"
  } else if (length(rels) == 1 && inherits(rels[[1]], "alpha")) {
    x <- rels[[1]]
    paste0("Cronbach's \u03B1 [95% CI] = ", round(x$total$raw_alpha, 2), " [",
           round(x$total$raw_alpha - 1.96 * x$total$ase, 2), ";",
           round(x$total$raw_alpha + 1.96 * x$total$ase, 2), "]")
  } else {
    "See details tab"
  }

}
