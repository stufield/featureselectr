
# Setup ----
# one fold of the first run: `.cost()` works on it
fold_cost <- function(fs, features = "f1") {
  resp <- fs$model_type$response
  .cost(.fitmodel(at_fold(fs), create_form(resp, features)))
}

# Testing ----
test_that("`cost = 'R2'` creates the cost function with the class of its method", {
  fs <- small_fs("lm", cost = "R2")
  expect_s3_class(fs, "fs_r2")
  expect_equal(fs$cost_fxn$display_name, "R-squared")
  expect_true(fs$cost_fxn$maximize)
})

test_that("`cost = 'R2'` is the squared correlation of the test fold", {
  fs  <- small_fs("lm", cost = "R2")
  val <- fold_cost(fs)
  expect_length(val, 1L)
  expect_gt(val, 0.5)     # `f1` is the response + noise
  expect_lte(val, 1)
})

test_that("`Search()` runs to the end with `cost = 'R2'`", {
  fs <- suppressMessages(Search(small_fs("lm", cost = "R2")))
  expect_true(fs$search_complete)
  expect_equal(fs$cross_val$search_progress$cumul_features[1L], "f1")
})

test_that("`cost = 'CCC'` is the concordance correlation of the test fold", {
  fs  <- small_fs("lm", cost = "CCC")
  val <- fold_cost(fs)
  expect_type(val, "double")
  expect_length(val, 1L)         # was the list of `calc_ccc()`
  expect_gt(val, 0.5)
  expect_lte(val, 1)
  tst  <- fs$cross_val$Run1$Fold1$test_rows
  pred <- .fitmodel(at_fold(fs), create_form("y", "f1"))$cross_val$Run1$Fold1
  expect_equal(val, helpr::calc_ccc(pred$test_predicts, fs$data$y[tst])$rho_c)
})

test_that("`Search()` runs to the end with `cost = 'CCC'`", {
  fs <- suppressMessages(Search(small_fs("lm", cost = "CCC")))
  expect_true(fs$search_complete)
  expect_true(all(is.finite(fs$cross_val$search_progress$cost_mean)))
})
