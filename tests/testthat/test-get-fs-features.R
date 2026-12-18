
# Setup -----
# fs_obj comes from 'helper.R'

fs_obj_complete <- readRDS(test_path("testdata/fs-obj-complete.rds"))


# Testing -----
test_that("`get_fs_features()` error catch for incomplete search objects", {
  x <- LETTERS
  expect_error(
    get_fs_features(x),   # default S3 method
    "There is no `get_fs_features()` S3 method for this class",
    fixed = TRUE
  )

  # trick into S3 but not feature_select object
  y <- structure(x, class = "fs_forward_model")
  expect_error(
    get_fs_features(y),  # caught by check_compete
    "`x` must be a `feature_select` object."
  )

  # this is for an incomplete fs_object
  expect_error(
    get_fs_features(fs_obj),
    "Feature selection has not yet been performed on this object. Perhaps run"
  )
})

test_that("`get_fs_features()` returns the correct features", {
  x <- get_fs_features(fs_obj_complete)
  y <- list(
    features_max = c("seq.2802.68", "seq.9251.29", "seq.1942.70",
                     "seq.5751.80", "seq.9608.12", "seq.5994.84",
                     "seq.8441.53", "seq.4461.56", "seq.9297.97",
                     "seq.8797.98"),
    features_1se = c("seq.2802.68", "seq.9251.29",
                     "seq.1942.70", "seq.9608.12",
                     "seq.5994.84", "seq.8797.98"),
    features_2se = c("seq.2802.68", "seq.9251.29",
                     "seq.1942.70", "seq.9608.12",
                     "seq.5994.84")
    ) |> add_class("fs_features")
  expect_equal(x, y)
})

test_that("`get_fs_features()` S3 print method", {
  x <- get_fs_features(fs_obj_complete)
  expect_s3_class(x, "fs_features")
  expect_snapshot(x)
})

# Minimize: MSE ----
test_that("`get_fs_features()` picks the minimum of a cost to minimize (forward)", {
  fs <- suppressMessages(Search(small_fs("lm", "forward", cost = "MSE")))
  prog <- fs$cross_val$search_progress
  expect_false(fs$cost_fxn$maximize)
  best <- which.min(prog$cost_mean)
  res  <- get_fs_features(fs)
  expect_equal(res$features_max,
               intersect(fs$candidate_features, head(prog$cumul_features, best)))
})

test_that("`get_fs_features()` picks the minimum of a cost to minimize (backward)", {
  fs <- suppressMessages(Search(small_fs("lm", "backward", cost = "MSE")))
  prog <- fs$cross_val$search_progress
  best <- which.min(prog$cost_mean)
  res  <- get_fs_features(fs)
  dropped <- setdiff(head(prog$elim_features, best), "All")
  expect_equal(res$features_max, setdiff(fs$candidate_features, dropped))
})

test_that("`get_fs_features()` of a cost to maximize is unchanged", {
  fs <- suppressMessages(Search(small_fs("lr", "forward", cost = "AUC")))
  prog <- fs$cross_val$search_progress
  best <- which.max(prog$cost_mean)
  expect_equal(get_fs_features(fs)$features_max,
               intersect(fs$candidate_features, head(prog$cumul_features, best)))
})

test_that("`get_fs_features()` has a result when all models are within the SE", {
  # a backward search with no model outside the SE of the best (noisy)
  fs <- suppressMessages(Search(small_fs("lm", "backward", cost = "MSE")))
  prog <- fs$cross_val$search_progress
  prog$cost_mean <- rep(prog$cost_mean[1L], nrow(prog))   # all equal
  fs$cross_val$search_progress <- prog
  res <- expect_no_error(get_fs_features(fs))
  expect_s3_class(res, "fs_features")
  expect_equal(res$features_1se, tail(prog$elim_features, 1L))
  expect_equal(res$features_2se, tail(prog$elim_features, 1L))
})

test_that("`get_fs_features()` has a result when the SE of the best model is 0", {
  fs <- suppressMessages(Search(small_fs("lr", "forward")))
  tbl <- fs$cross_val$cost_tables
  for ( step in names(tbl) ) {            # no variance among the folds
    tbl[[step]] <- lapply(tbl[[step]], function(.x) .x * 0 + 0.7)
  }
  fs$cross_val$cost_tables <- tbl
  res <- expect_no_error(get_fs_features(fs))
  expect_equal(res$features_1se, res$features_max)
})

test_that("`get_fs_features()` says the forward parameter search is deprecated", {
  x <- structure(list(), class = "fs_forward_param")
  expect_error(get_fs_features(x),
               "Forward Parameter Searches have been deprecated.", fixed = TRUE)
})
