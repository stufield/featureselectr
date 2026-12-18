
# Setup ----
# a fitted fold of the first run: `.cost()` works on it
fold_cost <- function(fs, features = "f1") {
  fs$cross_val$current_run  <- 1L
  fs$cross_val$current_fold <- 1L
  resp <- fs$model_type$response
  .cost(.fitmodel(fs, create_form(resp, features)))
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
