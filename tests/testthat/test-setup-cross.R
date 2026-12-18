# Setup ----
x <- list()
x$runs  <- 2L
x$folds <- 5L
x$data <- mtcars
x$random_seed <- 123L

flatten <- function(x) {
  unlist(x, recursive = FALSE, use.names = FALSE) |>
    unlist(recursive = FALSE, use.names = TRUE)
}

# Testing ----
test_that("`setup_cross()` returns correct 2x5 indices for cross-val setup", {
  cv <- setup_cross.feature_select(x)$cross_val
  expect_snapshot(flatten(cv))
})

test_that("`setup_cross()` returns correct indices for proper cross validation", {
  # do a single run
  x$runs <- 1L
  cv <- setup_cross.feature_select(x)$cross_val |>
    unlist(recursive = FALSE, use.names = FALSE)

  # ensure that test/train are set unique
  train_test_intersect <- vapply(cv, function(.x) {
    identical(
      intersect(.x$test_rows, .x$training_rows),
      integer(0)     # expect no overlap
    )
  }, NA)
  expect_true(all(train_test_intersect))

  # ensure that all samples are tested once and only once
  test_idx <- lapply(cv, `[[`, i = "test_rows") |> unlist()
  data_idx <- seq_len(nrow(x$data))
  expect_equal(anyDuplicated(test_idx), 0L) # no duplicates
  expect_length(test_idx, nrow(x$data))     # one entry for each row
  expect_setequal(test_idx, data_idx)       # sets are equal
})

test_that("`setup_cross_strat()` returns stratified setup based on 'vs' column", {
  x$cross_val$strat_column <- "vs"
  x$cross_val$runs  <- x$runs
  x$cross_val$folds <- x$folds
  cv_strat <- setup_cross_strat.feature_select(x)$cross_val
  expect_snapshot(flatten(cv_strat))
})

test_that("`setup_cross_strat()` errors when 'strat_column' is too uniform", {
  x$data$foo <- "bar"   # all same
  x$cross_val$strat_column <- "foo"
  x$cross_val$folds <- x$folds
  expect_snapshot(setup_cross_strat.feature_select(x), error = TRUE)

  x$data$foo[1:3L] <- "baz"   # extreme bias
  expect_snapshot(setup_cross_strat.feature_select(x), error = TRUE)
})


# Every row is tested once ----
# the checks of one run of the folds of `fs`
check_folds <- function(fs, run = "Run1") {
  folds <- fs$cross_val[[run]]
  test  <- lapply(folds, `[[`, "test_rows")
  train <- lapply(folds, `[[`, "training_rows")
  all_rows <- seq_len(nrow(fs$data))
  expect_setequal(unlist(test), all_rows)          # every row is tested ...
  expect_equal(anyDuplicated(unlist(test)), 0L)    # ... once
  for ( f in seq_along(folds) ) {
    expect_length(intersect(test[[f]], train[[f]]), 0L)
    expect_setequal(c(test[[f]], train[[f]]), all_rows)
  }
}

test_that("`sample_rows()` samples the elements, even of a single number", {
  withr::local_seed(1L)
  expect_equal(sample_rows(9L, 1L), 9L)       # `sample(9L, 1L)` is 1:9
  expect_equal(sample_rows(integer(0), 0L), integer(0))
  expect_setequal(sample_rows(c(4L, 8L, 9L), 3L), c(4L, 8L, 9L))
})

test_that("`setup_cross()` tests every row once when the last fold has 1 row", {
  # 7 rows in 5 folds: 2, 2, 1, 1, 1; the last fold has 1 row left to sample
  d <- small_data(7L)
  d$class <- factor(rep(c("ctl", "dis"), length.out = 7L))
  for ( seed in 1:5 ) {
    fs <- small_fs(data = d, runs = 3L, folds = 5L, random_seed = seed)
    for ( run in paste0("Run", 1:3) ) {
      check_folds(fs, run)
    }
  }
})

test_that("`setup_cross_strat()` tests every row once when a class has 1 row left", {
  d <- small_data(10L)                       # 5 and 5
  d$class <- factor(rep(c("ctl", "dis"), c(7L, 3L)))
  for ( seed in 1:5 ) {
    fs <- small_fs(data = d, runs = 2L, folds = 3L, stratify = TRUE,
                   random_seed = seed)
    for ( run in paste0("Run", 1:2) ) {
      check_folds(fs, run)
    }
  }
})

test_that("`folds = 1` tests and trains on all of the rows", {
  d <- small_data()
  for ( strat in c(FALSE, TRUE) ) {
    fs <- small_fs(data = d, runs = 2L, folds = 1L, stratify = strat)
    for ( run in paste0("Run", 1:2) ) {
      expect_named(fs$cross_val[[run]], "Fold1")
      expect_setequal(fs$cross_val[[run]]$Fold1$test_rows, seq_len(nrow(d)))
      expect_setequal(fs$cross_val[[run]]$Fold1$training_rows, seq_len(nrow(d)))
    }
  }
})

test_that("the folds are stratified by the class, and set by the seed", {
  d  <- small_data()
  d$class <- factor(rep(c("ctl", "dis"), c(30L, 10L)))     # 75% ctl
  fs <- small_fs(data = d, runs = 2L, folds = 5L, stratify = TRUE)
  for ( run in paste0("Run", 1:2) ) {
    check_folds(fs, run)
    prev <- vapply(fs$cross_val[[run]], function(.f) {
      mean(d$class[.f$test_rows] == "ctl")
    }, 1)
    expect_equal(unname(prev), rep(0.75, 5L))    # as in the full set
  }
  again <- small_fs(data = d, runs = 2L, folds = 5L, stratify = TRUE)
  expect_equal(again$cross_val, fs$cross_val)
  other <- small_fs(data = d, runs = 2L, folds = 5L, stratify = TRUE,
                    random_seed = 9L)
  expect_false(isTRUE(all.equal(other$cross_val, fs$cross_val)))
})
