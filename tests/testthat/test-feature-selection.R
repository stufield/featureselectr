
# Setup ----
# fs_obj comes from 'helper.R'

# Testing ----
test_that("the feature select object is created correctly", {
  expect_s3_class(fs_obj, "feature_select")
  expect_named(fs_obj, c("data", "candidate_features", "model_type",
                         "search_type", "cost", "cost_fxn",
                         "runs", "folds", "random_seed", "cross_val",
                         "search_complete", "call"))
  expect_equal(fs_obj$runs, 5L)
  expect_equal(fs_obj$folds, 5L)
  expect_false(fs_obj$cross_val$stratify)
  expect_false(fs_obj$search_complete)
  expect_equal(fs_obj$cost, "AUC")
  expect_equal(fs_obj$random_seed, 101L)
  expect_equal(fs_obj$cross_val$runs, fs_obj$runs)
  expect_equal(fs_obj$cross_val$folds, fs_obj$folds)
  expect_snapshot(fs_obj)
})

test_that("the feature select update() method works correctly", {
  fs_strat <- update(fs_obj, stratify = TRUE)  # test the stratify option
  expect_s3_class(fs_strat, "feature_select")
  expect_snapshot(fs_strat)
})


# Input of `data` ----
test_that("`feature_selection()` checks that `data` is a data frame, first", {
  mt <- model_type_lr("class")
  st <- search_type_forward_model()
  # a matrix has no column `class` either, but the data type is the problem
  expect_error(
    feature_selection(as.matrix(small_data()), "f1", mt, st),
    "Wrong data type for `data =` argument."
  )
  expect_error(
    feature_selection(small_data()$f1, "f1", mt, st),
    "Wrong data type for `data =` argument."
  )
  expect_error(
    feature_selection(small_data(), "f1", model_type_lr("foo"), st),
    "The column 'foo' is not in `names(data)`.", fixed = TRUE
  )
})

test_that("`feature_selection()` keeps the names of the columns of a tibble", {
  d <- small_data()
  names(d)[names(d) == "f2"] <- "my feature-2"
  tbl <- tibble::as_tibble(d)
  fs  <- feature_selection(tbl, c("f1", "my feature-2"), model_type_lr("class"),
                           search_type_forward_model(), runs = 2L, folds = 2L)
  expect_s3_class(fs$data, "data.frame")
  expect_false(inherits(fs$data, "tbl_df"))
  expect_true("my feature-2" %in% names(fs$data))
  expect_equal(names(fs$data), names(d))
  fs <- suppressMessages(Search(fs))
  expect_true(fs$search_complete)
})


# Input of `candidate_features` ----
test_that("`feature_selection()` checks the `candidate_features`", {
  d  <- small_data()
  mt <- model_type_lr("class")
  st <- search_type_forward_model()
  fs <- function(ft) feature_selection(d, ft, mt, st, runs = 2L, folds = 2L)
  expect_s3_class(fs(c("f1", "f2")), "feature_select")
  expect_error(fs(character(0)), "must be a character vector of column names")
  expect_error(fs(NULL), "must be a character vector of column names")
  expect_error(fs(1:2), "must be a character vector of column names")
  expect_error(fs(c("f1", NA)), "must be a character vector of column names")
  expect_error(fs(c("f1", "f2", "f1")), "must be unique: 'f1' more than once",
               fixed = TRUE)
  expect_error(fs(c("f1", "nope", "zzz")),
               "not in `names(data)`: 'nope', 'zzz'", fixed = TRUE)
  expect_error(fs(c("f1", "class")),
               "The response 'class' cannot be a candidate feature.",
               fixed = TRUE)
})


# Input of `runs`, `folds` and `random_seed` ----
test_that("`feature_selection()` checks `runs`, `folds` and `random_seed`", {
  d  <- small_data()
  mt <- model_type_lr("class")
  st <- search_type_forward_model()
  fs <- function(...) feature_selection(d, c("f1", "f2"), mt, st, ...)
  expect_s3_class(fs(runs = 3L, folds = 4L, random_seed = 7L), "feature_select")
  expect_s3_class(fs(runs = 3, folds = 4, random_seed = -7), "feature_select")
  for ( bad in list(0L, -1L, 1.5, NA_integer_, Inf, "2", c(2L, 3L), NULL) ) {
    expect_error(fs(runs = bad), "`runs` must be a single whole number >= 1.",
                 fixed = TRUE)
    expect_error(fs(folds = bad), "`folds` must be a single whole number >= 1.",
                 fixed = TRUE)
  }
  expect_error(fs(random_seed = 1.5), "`random_seed` must be a single whole",
               fixed = TRUE)
  expect_error(fs(random_seed = NA_integer_), "`random_seed` must be",
               fixed = TRUE)
  expect_error(fs(random_seed = NULL), "`random_seed` must be", fixed = TRUE)
  expect_error(fs(folds = 41L),
               "`folds` (41) cannot be more than the rows of `data` (40).",
               fixed = TRUE)
  expect_s3_class(fs(folds = 40L), "feature_select")   # leave-one-out
})


# Input of `stratify`, `bootstrap`, `strat_column` ----
test_that("`feature_selection()` checks `stratify`, `bootstrap` and `strat_column`", {
  d  <- small_data()
  mt <- model_type_lr("class")
  st <- search_type_forward_model()
  fs <- function(...) {
    feature_selection(d, c("f1", "f2"), mt, st, runs = 2L, folds = 2L, ...)
  }
  for ( bad in list(NA, "TRUE", 1L, c(TRUE, FALSE), NULL) ) {
    expect_error(fs(stratify = bad), "`stratify` must be `TRUE` or `FALSE`.",
                 fixed = TRUE)
    expect_error(fs(bootstrap = bad), "`bootstrap` must be `TRUE` or `FALSE`.",
                 fixed = TRUE)
  }
  expect_error(fs(bootstrap = TRUE), "`bootstrap = TRUE` is not implemented",
               fixed = TRUE)
  expect_error(fs(strat_column = "nope"), "`strat_column` must be `NULL` or",
               fixed = TRUE)
  expect_error(fs(strat_column = c("class", "f1")),
               "`strat_column` must be `NULL` or", fixed = TRUE)
  expect_error(fs(strat_column = 1L), "`strat_column` must be `NULL` or",
               fixed = TRUE)
  x <- fs(stratify = TRUE, strat_column = "class")
  expect_true(x$cross_val$stratify)
  expect_equal(x$cross_val$strat_column, "class")
  expect_equal(fs()$cross_val$strat_column, "class")    # the default: response
})


# The `cost` fits the model ----
test_that("`feature_selection()` accepts the costs that fit the model type", {
  for ( cst in c("AUC", "sens", "spec") ) {
    expect_s3_class(small_fs("lr", cost = cst), "feature_select")
    expect_s3_class(small_fs("nb", cost = cst), "feature_select")
  }
  for ( cst in c("R2", "CCC", "MSE") ) {
    expect_s3_class(small_fs("lm", cost = cst), "feature_select")
  }
})

test_that("`feature_selection()` errors for a cost that does not fit the model", {
  for ( cst in c("R2", "CCC", "MSE") ) {
    expect_error(small_fs("lr", cost = cst),
                 "does not fit a classification model. Choose one of: 'AUC'")
    expect_error(small_fs("nb", cost = cst), "does not fit a classification")
  }
  for ( cst in c("AUC", "sens", "spec") ) {
    expect_error(small_fs("lm", cost = cst),
                 "does not fit a linear regression model. Choose one of: 'R2'")
  }
  # the default cost is for a classification
  expect_error(
    feature_selection(small_data(), "f1", model_type_lm("y"),
                      search_type_forward_model()),
    "`cost = \"AUC\"` does not fit a linear regression model", fixed = TRUE
  )
})

test_that("`feature_selection()` needs a binary response for a classification", {
  d <- small_data()
  d$class <- factor(rep(c("a", "b", "c"), length.out = nrow(d)))
  expect_error(small_fs("lr", data = d),
               "must have exactly 2 classes for a logistic regression or naive",
               fixed = TRUE)
  expect_error(small_fs("nb", data = d), "not 3.", fixed = TRUE)
  d$class <- "a"
  expect_error(small_fs("lr", data = d), "not 1.", fixed = TRUE)
  d <- small_data()
  d$class[3L] <- NA                  # a missing value is not a class
  expect_s3_class(small_fs("lr", data = d), "feature_select")
  d$class <- as.integer(d$class)     # numeric 0/1 is fine
  expect_s3_class(small_fs("nb", data = d), "feature_select")
})


# `update()` ----
# `update()` evaluates the original call: made here, in the test
test_that("`update()` changes the arguments and keeps the others", {
  d  <- small_data()
  mt <- model_type_lr("class")
  st <- search_type_forward_model()
  fs  <- feature_selection(d, c("f1", "f2"), mt, st, runs = 2L, folds = 2L)
  fs2 <- update(fs, folds = 4L, cost = "sens")
  expect_equal(fs2$folds, 4L)
  expect_equal(fs2$runs, 2L)                     # kept
  expect_equal(fs2$cost, "sens")
  expect_equal(fs2$random_seed, fs$random_seed)  # the same seed, if not set
  expect_equal(update(fs, random_seed = 5L)$random_seed, 5L)
  expect_equal(update(fs)$cross_val, fs$cross_val)
})

test_that("`update()` is an error for an argument that is not named", {
  d  <- small_data()
  mt <- model_type_lr("class")
  st <- search_type_forward_model()
  fs <- feature_selection(d, c("f1", "f2"), mt, st)
  expect_error(update(fs, 3L),
               "All arguments to `update()` must be named: `argument = value`.",
               fixed = TRUE)
  expect_error(update(fs, folds = 3L, "sens"), "must be named", fixed = TRUE)
})

test_that("`update()` checks the new arguments, as the constructor", {
  d  <- small_data()
  mt <- model_type_lr("class")
  st <- search_type_forward_model()
  fs <- feature_selection(d, c("f1", "f2"), mt, st)
  expect_error(update(fs, folds = 0L), "`folds` must be a single whole number")
  expect_error(update(fs, cost = "MSE"), "does not fit a classification model")
})


test_that("`print()` counts the candidates and not the response", {
  fs <- small_fs("lr", features = c("f1", "f2"))
  out <- capture.output(print(fs))
  expect_match(grep("FeatureData", out, value = TRUE), "2")
  expect_match(grep("Rows", out, value = TRUE), "40")
  expect_match(grep("Columns", out, value = TRUE), "5")
})

# `update()` evaluates the original call: the object is made here, in the test
completed_fs <- function(env = parent.frame()) {
  env$d  <- small_data()
  env$mt <- model_type_lr("class")
  env$st <- search_type_forward_model(max_steps = 2L)
  # the call that is stored in the object names `d`, `mt` and `st`
  call <- quote(feature_selection(d, c("f1", "f2"), mt, st, runs = 2L, folds = 2L))
  suppressMessages(Search(eval(call, env)))
}

test_that("`update()` of a completed object asks before it over-writes, if interactive", {
  fs <- completed_fs()
  expect_true(fs$search_complete)
  local_mocked_bindings(is_interactive = function() TRUE)
  for ( ans in c("n", "N", "c", "C") ) {
    local_mocked_bindings(readline = function(...) ans, .package = "base")
    expect_error(update(fs, folds = 4L), "stopped at user's request")
  }
})

test_that("`update()` of a completed object goes on if the answer is yes", {
  fs <- completed_fs()
  local_mocked_bindings(is_interactive = function() TRUE)
  local_mocked_bindings(readline = function(...) "y", .package = "base")
  fs2 <- update(fs, folds = 4L)
  expect_equal(fs2$folds, 4L)
  expect_false(fs2$search_complete)       # a new, unsearched, object
})

test_that("`update()` of a completed object does not ask if not interactive", {
  fs <- completed_fs()
  local_mocked_bindings(is_interactive = function() FALSE)
  local_mocked_bindings(
    readline = function(...) stop("must not be asked"), .package = "base"
  )
  fs2 <- update(fs, folds = 4L)
  expect_equal(fs2$folds, 4L)
})
