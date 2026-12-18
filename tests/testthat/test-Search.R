
# Setup ----
# fs_obj comes from 'helper.R'
fs_obj_complete <- readRDS(test_path("testdata/fs-obj-complete.rds"))

# Testing ----
test_that("the `Search()` algorithm generates a completed object correctly", {
  expect_s3_class(fs_obj_complete, "feature_select")
  expect_named(fs_obj_complete, c("data", "candidate_features", "model_type",
                                  "search_type", "cost", "cost_fxn",
                                  "runs", "folds", "random_seed", "cross_val",
                                  "search_complete", "call"))
  expect_equal(names(fs_obj), names(fs_obj_complete))
  expect_equal(fs_obj$runs, fs_obj_complete$runs)
  expect_equal(fs_obj$folds, fs_obj_complete$folds)
  expect_equal(fs_obj$cross_val$stratify, fs_obj_complete$cross_val$stratify)
  expect_true(fs_obj_complete$search_complete)
  expect_equal(fs_obj$cost, fs_obj_complete$cost)
  expect_equal(fs_obj$random_seed, fs_obj_complete$random_seed)
  expect_snapshot(fs_obj_complete)
})


# Errors ----
test_that("`Search()` has no method for objects that are not `feature_select`", {
  expect_error(Search(LETTERS),
               "Could not find a S3 method for object of this class: 'character'",
               fixed = TRUE)
  expect_error(Search(mtcars), "Could not find a S3 method", fixed = TRUE)
})

test_that("`Search()` cannot search a completed object again", {
  expect_error(Search(fs_obj_complete),
               "This object has already performed a search")
})

test_that("`check_feature_select()` catches a mix up of model and search type", {
  fs <- small_fs("lr")
  mixed <- fs
  mixed$model_type  <- fs$search_type
  mixed$search_type <- fs$model_type
  expect_error(check_feature_select(mixed), "mixed up `model_type`")
  mixed2 <- fs
  mixed2$model_type <- fs$search_type      # only 1 of the 2 is mixed up
  expect_error(check_feature_select(mixed2), "mixed up `model_type`")
  mixed3 <- fs
  mixed3$search_type <- fs$model_type
  expect_error(check_feature_select(mixed3), "mixed up `model_type`")
  no_resp <- fs
  no_resp$model_type$response <- NULL
  expect_error(check_feature_select(no_resp),
               "No `response` in `model_type` definition.", fixed = TRUE)
  no_steps <- fs
  no_steps$search_type$max_steps <- NULL
  expect_error(check_feature_select(no_steps),
               "No `max_steps` defined", fixed = TRUE)
  expect_error(Search(no_steps), "No `max_steps` defined", fixed = TRUE)
  expect_invisible(check_feature_select(fs))
  expect_invisible(check_feature_select(small_fs("lm", "backward")))
})

test_that("`check_complete()` says to run `Search()` for an incomplete object", {
  fs <- small_fs("lr")
  expect_error(check_complete(LETTERS),
               "`x` must be a `feature_select` object.", fixed = TRUE)
  expect_invisible(check_complete(fs_obj_complete))
  expect_error(check_complete(fs),
               "Feature selection has not yet been performed on this object.",
               fixed = TRUE)
  expect_error(check_complete(fs), "Perhaps run .*Search\\(.*\\).*\\?")
})

# Forward ----
test_that("the forward `Search()` adds 1 feature at each step", {
  fs <- suppressMessages(Search(small_fs("lr", "forward", runs = 3L, folds = 2L)))
  prog <- fs$cross_val$search_progress
  expect_true(fs$search_complete)
  expect_equal(prog$step, 1:3)                         # 3 is the `max_steps`
  expect_equal(prog$cumul_features[1L], "f1")          # the informative one
  expect_setequal(prog$cumul_features, c("f1", "f2", "f3"))
  expect_false(anyDuplicated(prog$cumul_features) > 0L)
  expect_true(all(prog$cost_lower_ci95 <= prog$cost_mean))
  expect_true(all(prog$cost_mean <= prog$cost_upper_ci95))
  tbl <- fs$cross_val$cost_tables
  expect_named(tbl, paste0("Step_", 1:3))
  expect_named(tbl$Step_1, c("f1", "f2", "f3"))        # every candidate
  expect_named(tbl$Step_3, prog$cumul_features[3L])    # 1 left
  expect_equal(dim(tbl$Step_1$f1), c(3L, 2L))          # runs x folds
  expect_equal(dimnames(tbl$Step_1$f1),
               list(paste0("Run", 1:3), paste0("Fold", 1:2)))
  # the mean of the best candidate is the mean of its table
  expect_equal(prog$cost_mean[1L], mean(tbl$Step_1$f1))
  expect_equal(prog$cost_mean[1L], max(vapply(tbl$Step_1, mean, 1)))
})

test_that("the forward `Search()` is no longer than the number of candidates", {
  fs <- small_fs("lr", features = c("f1", "f2"))    # `max_steps` is 3L
  expect_equal(fs$search_type$max_steps, 2L)
  fs <- suppressMessages(Search(fs))
  expect_equal(nrow(fs$cross_val$search_progress), 2L)
})

test_that("the `Search()` minimizes a cost to minimize", {
  fs <- suppressMessages(Search(small_fs("lm", "forward", cost = "MSE")))
  tbl <- fs$cross_val$cost_tables$Step_1
  expect_equal(fs$cross_val$search_progress$cumul_features[1L],
               names(which.min(vapply(tbl, mean, 1))))
})

# Backward ----
test_that("the backward `Search()` starts with all features, and drops 1 at a time", {
  fs <- suppressMessages(Search(small_fs("lr", "backward", runs = 3L, folds = 2L)))
  prog <- fs$cross_val$search_progress
  expect_equal(prog$step, 1:4)                        # all + 3 candidates
  expect_equal(prog$elim_features[1L], "All")
  expect_setequal(prog$elim_features, c("All", "f1", "f2", "f3"))
  expect_equal(prog$elim_features[4L], "f1")          # the best is kept last
  tbl <- fs$cross_val$cost_tables
  expect_named(tbl, paste0("Step_", 1:4))
  expect_named(tbl$Step_1, "All")
  expect_named(tbl$Step_2, c("f1", "f2", "f3"))
  expect_equal(dim(tbl$Step_2$f1), c(3L, 2L))
  expect_equal(prog$cost_mean[2L], max(vapply(tbl$Step_2, mean, 1)))
})

# Reproducible ----
test_that("`Search()` gives the same results with the same seed, and not another", {
  a <- suppressMessages(Search(small_fs("lr", random_seed = 5L)))
  b <- suppressMessages(Search(small_fs("lr", random_seed = 5L)))
  d <- suppressMessages(Search(small_fs("lr", random_seed = 6L)))
  expect_equal(a$cross_val$search_progress, b$cross_val$search_progress)
  expect_false(isTRUE(all.equal(a$cross_val$cost_tables, d$cross_val$cost_tables)))
})

# Parallel ----
test_that("the parallel `Search()` gives the results of the serial", {
  skip_on_os("windows")
  fs <- small_fs("lr", runs = 4L, folds = 2L)
  serial   <- suppressMessages(Search(fs))
  parallel <- suppressMessages(Search(fs, num_cores = 2L))
  expect_equal(parallel$cross_val$search_progress,
               serial$cross_val$search_progress)
  expect_equal(parallel$cross_val$cost_tables, serial$cross_val$cost_tables)
})

test_that("`Search()` warns that the cores should be the runs", {
  skip_on_os("windows")
  msgs <- testthat::capture_messages(
    capture.output(Search(small_fs("lr", runs = 1L), num_cores = 2L))
  )
  expect_match(paste(msgs, collapse = ""), "more cores")
  expect_match(paste(msgs, collapse = ""), "ensure you set the number of cores")
})
