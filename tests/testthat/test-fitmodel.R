
# Testing ----
test_that("`.fitmodel()` of a logistic regression adds the test predictions", {
  fs  <- at_fold(small_fs("lr"))
  res <- .fitmodel(fs, create_form("class", "f1"))
  pred <- res$cross_val$Run1$Fold1$test_predicts
  expect_length(pred, length(fs$cross_val$Run1$Fold1$test_rows))
  expect_true(all(pred >= 0 & pred <= 1))
  expect_null(fs$cross_val$Run1$Fold1$test_predicts)  # x is not modified
})

test_that("`.fitmodel()` makes a factor of the response of a logistic regression", {
  d <- small_data()
  d$class <- as.integer(d$class) - 1L     # 0/1 numeric
  fs  <- at_fold(small_fs("lr", data = d))
  res <- .fitmodel(fs, create_form("class", "f1"))
  expect_true(is.factor(res$data$class))
  expect_length(res$cross_val$Run1$Fold1$test_predicts, 20L)
})

test_that("`.fitmodel()` of naive Bayes predicts the probability of level 2", {
  fs   <- at_fold(small_fs("nb"))
  res  <- .fitmodel(fs, create_form("class", "f1"))
  pred <- res$cross_val$Run1$Fold1$test_predicts
  expect_length(pred, 20L)
  expect_true(all(pred >= 0 & pred <= 1))
  # `f1` is higher for "dis"
  tst <- fs$cross_val$Run1$Fold1$test_rows
  expect_gt(mean(pred[fs$data$class[tst] == "dis"]),
            mean(pred[fs$data$class[tst] == "ctl"]))
})

test_that("`.fitmodel()` of naive Bayes keeps a vector of probabilities, not a tibble", {
  # `predict()` of `libml` is a tibble, 1 column for each class
  fs   <- at_fold(small_fs("nb"))
  fit  <- libml::fit_nb(class ~ f1, data = fs$data[, c("class", "f1")])
  expect_s3_class(predict(fit, fs$data[1:3, ], type = "raw"), "tbl_df")
  pred <- .fitmodel(fs, create_form("class", "f1"))$cross_val$Run1$Fold1$test_predicts
  expect_type(pred, "double")
  expect_false(is.data.frame(pred))
  expect_null(dim(pred))
  expect_false(anyNA(pred))
})

test_that("`.fitmodel()` of naive Bayes works with numeric 0/1 levels", {
  d <- small_data()
  d$class <- as.integer(d$class) - 1L        # the levels are then "0" and "1"
  fs  <- at_fold(small_fs("nb", data = d))
  res <- .fitmodel(fs, create_form("class", "f1"))
  pred <- res$cross_val$Run1$Fold1$test_predicts
  expect_type(pred, "double")
  tst <- fs$cross_val$Run1$Fold1$test_rows
  expect_gt(mean(pred[d$class[tst] == 1L]), mean(pred[d$class[tst] == 0L]))
})

test_that("`Search()` works with naive Bayes, for each cost of a classification", {
  for ( cst in c("AUC", "sens") ) {
    fs <- suppressMessages(Search(small_fs("nb", cost = cst)))
    expect_true(fs$search_complete)
    expect_equal(fs$cross_val$search_progress$cumul_features[1L], "f1")
    expect_true(all(is.finite(fs$cross_val$search_progress$cost_mean)))
  }
})

test_that("`.fitmodel()` of a linear regression predicts the response", {
  fs   <- at_fold(small_fs("lm"))
  res  <- .fitmodel(fs, create_form("y", "f1"))
  pred <- res$cross_val$Run1$Fold1$test_predicts
  tst  <- fs$cross_val$Run1$Fold1$test_rows
  expect_length(pred, 20L)
  expect_gt(cor(unname(pred), fs$data$y[tst]), 0.9)
})

test_that("`.fitmodel()` of a linear regression coerces a non-numeric response", {
  d <- small_data()
  d$y <- as.character(round(d$y, 3L))      # numbers as a character vector
  fs  <- at_fold(small_fs("lm", data = d))
  expect_false(is.numeric(fs$data$y))
  res <- .fitmodel(fs, create_form("y", "f1"))
  expect_true(is.numeric(res$data$y))
  expect_length(res$cross_val$Run1$Fold1$test_predicts, 20L)
})

test_that("`.fitmodel()` needs the current run and fold", {
  fs <- small_fs("lr")
  expect_error(.fitmodel(fs, create_form("class", "f1")),
               "Invalid current *run*", fixed = TRUE)
  fs$cross_val$current_run <- 1L
  expect_error(.fitmodel(fs, create_form("class", "f1")),
               "Invalid current *fold*", fixed = TRUE)
})
