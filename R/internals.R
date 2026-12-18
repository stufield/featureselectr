# Internal utilities

get_run  <- function(x) {
  run <- x$cross_val$current_run
  if ( is.null(run) ) {
    stop("Invalid current *run* in `feature_select` object.", call. = FALSE)
  }
  paste0("Run", run)
}

get_fold <- function(x) {
  fold <- x$cross_val$current_fold
  if ( is.null(fold) ) {
    stop("Invalid current *fold* in `feature_select` object.", call. = FALSE)
  }
  paste0("Fold", fold)
}

calc_CI95 <- function(x) {
  mu <- mean(x)
  se <- sd(x) / sqrt(length(x))
  data.frame(lower = (mu - (1.96 * se)),
             mean  = mu,
             upper = (mu + (1.96 * se)))
}

#' Check if Search is Complete
#'
#' Catch for Search not yet performed on the `feature_select` object?
#' Incomplete search object.
#' @return If complete, does nothing. Just a pass through.
#' @noRd
check_complete <- function(x) {
  stopifnot("`x` must be a `feature_select` object." = is_feature_select(x))
  .code <- function(x) {
    paste0("\033[90m", encodeString(x, quote = "`"), "\033[39m")
  }

  if ( !x$search_complete ) {
    obj <- as.character(sys.calls()[[1L]][2L])
    stop(
      signal_oops("Feature selection not yet been performed on this object."),
      signal_info(
        paste0("Nothing to do here. Perhaps run ",
               .code(sprintf("Search(%s)", obj)), "?")
      )
    )
  }
  invisible()
}


#' Checks `feature_select` Object
#'
#' Check the `feature_select` object for abnormalities in
#'   its construction and incongruencies in models/searches.
#'
#' @param x A `feature_select` class object.
#' @noRd
check_feature_select <- function(x) {

  msg <- paste("Looks like you mixed up `model_type` ",
               "and `search_type` in object definition.")

  if ( inherits(x$model_type, c("fs_forward_model", "fs_backward_model") ) ) {
    stop(msg, call. = FALSE)
  }
  if ( inherits(x$search_type, c("fs_nb", "fs_lr", "fs_lm") ) ) {
    stop(msg, call. = FALSE)
  }
  if ( !"response" %in% names(x$model_type) ) {
    stop("No `response` in `model_type` definition.", call. = FALSE)
  }
  if ( sum(grepl("forward", class(x$search_type))) > 0 &&
       !"max_steps" %in% names(x$search_type) ) {
    stop(
      "No `max_steps` defined ... not compatible with a Forward search.",
      call. = FALSE
    )
  }
}


#' Set up Parallel Processing
#'
#' Performs checks and traps necessary for proper parallel
#'   processing via \pkg{parallel} and [parallel::mclapply()].
#'   Only supported on Linux systems.
#'
#' @param num_cores `integer(1)`. The number of cores to use.
#' @param sys `character(1)`. The system, to test the others.
#'
#' @return `integer(1)`. The number of cores to be used.
#'
#' @importFrom parallel mclapply
#' @noRd
parallel_setup <- function(num_cores, sys = R.Version()$system) {

  check_count(num_cores, "num_cores")
  num_cores <- as.integer(num_cores)

  if ( num_cores > 1L ) {                 # Checks for parallel processing
    if ( grepl("linux|darwin", sys) ) {   # Linux or MacOS systems
      signal_info(
        "Using", value(num_cores), "CPU cores for parallel processing."
      )
    } else if ( grepl("ming", sys) ) {   # Windows system
      signal_oops("Parallel processing is not supported on Windows systems.")
      signal_info("Setting `num_cores = 1L` and continuing in serial.")
      num_cores <- 1L
    } else {
      stop("Unknown operating system: ", value(sys), call. = FALSE)
    }
  }
  num_cores
}


#' Check the Candidate Features
#'
#' The candidates are in the data, and are not the response (a model of the
#'   response by itself). Otherwise `Search()` fails deep inside a model fit.
#'
#' @param x `character(n)`. The candidate features.
#' @param data The data frame.
#' @param response `character(1)`. The response column.
#' @noRd
check_candidates <- function(x, data, response) {
  if ( !is.character(x) || length(x) == 0L || anyNA(x) ) {
    stop("`candidate_features` must be a character vector of column names.",
         call. = FALSE)
  }
  if ( anyDuplicated(x) > 0L ) {
    stop("`candidate_features` must be unique: ",
         value(unique(x[duplicated(x)])), " more than once.", call. = FALSE)
  }
  miss <- setdiff(x, names(data))
  if ( length(miss) > 0L ) {
    stop("The `candidate_features` are not in `names(data)`: ",
         value(miss), call. = FALSE)
  }
  if ( response %in% x ) {
    stop("The response ", value(response), " cannot be a candidate feature.",
         call. = FALSE)
  }
  invisible(x)
}


# A single whole number >= `min`: `runs`, `folds`, ...
check_count <- function(x, name, min = 1L) {
  if ( !is.numeric(x) || length(x) != 1L || !is.finite(x) ||
       x != round(x) || x < min ) {
    stop("`", name, "` must be a single whole number >= ", min, ".",
         call. = FALSE)
  }
  invisible(x)
}


# The cost must fit the model: `.cost()` of a classification cost (AUC, sens,
#   spec) needs a binary response and the probabilities of `lr` and `nb`, and
#   those of a regression cost (R2, CCC, MSE) a numeric response and the
#   predictions of `lm`. The other combinations only fail deep in `Search()`.
check_model_cost <- function(model_type, cost, data) {
  response <- model_type$response
  if ( inherits(model_type, c("fs_lr", "fs_nb")) ) {
    ok <- c("AUC", "sens", "spec")
    n_class <- length(unique(stats::na.omit(data[[response]])))
    if ( n_class != 2L ) {
      stop("The response ", value(response), " must have exactly 2 classes ",
           "for a logistic regression or naive Bayes model, not ", n_class,
           ".", call. = FALSE)
    }
  } else {
    ok <- c("R2", "CCC", "MSE")
  }
  if ( !cost %in% ok ) {
    stop("`cost = ", encodeString(cost, quote = "\""), "` does not fit a ",
         ifelse(inherits(model_type, "fs_lm"), "linear regression",
                "classification"), " model. Choose one of: ",
         value(ok), call. = FALSE)
  }
  invisible(cost)
}


# The arguments that set up the cross-validation of `feature_selection()`
check_cv_args <- function(data, runs, folds, random_seed, stratify, bootstrap,
                          strat_column) {
  check_count(runs, "runs")
  check_count(folds, "folds")
  check_count(random_seed, "random_seed", min = -.Machine$integer.max)
  for ( arg in c("stratify", "bootstrap") ) {
    if ( !isTRUE(get(arg)) && !isFALSE(get(arg)) ) {
      stop("`", arg, "` must be `TRUE` or `FALSE`.", call. = FALSE)
    }
  }
  if ( bootstrap ) {
    stop("`bootstrap = TRUE` is not implemented: the data are set up in ",
         "cross-validation folds. Use `runs` and `folds`.", call. = FALSE)
  }
  if ( !is.null(strat_column) &&
       !( is.character(strat_column) && length(strat_column) == 1L &&
          strat_column %in% names(data) ) ) {
    stop("`strat_column` must be `NULL` or a single column name of `data`.",
         call. = FALSE)
  }
  if ( folds > nrow(data) ) {
    stop("`folds` (", folds, ") cannot be more than the rows of `data` (",
         nrow(data), ").", call. = FALSE)
  }
  invisible()
}


# A package in `Suggests` that is needed: say so, before the work is done
check_pkg <- function(pkg, why) {
  missing <- !vapply(pkg, requireNamespace, NA, quietly = TRUE)
  if ( any(missing) ) {
    stop("The ", value(pkg[missing]), " package", if ( sum(missing) > 1L ) "s",
         " must be installed ", why, ".", call. = FALSE)
  }
  invisible(pkg)
}


# A single string that is not missing (nor blank): a column, a title, ...
check_string <- function(x, name) {
  if ( !is.character(x) || length(x) != 1L || is.na(x) || !nzchar(x) ) {
    stop("`", name, "` must be a single, non-empty string.", call. = FALSE)
  }
  invisible(x)
}
