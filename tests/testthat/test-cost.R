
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

test_that("`cost = 'sens'` is the sum of the sensitivity and specificity", {
  fs <- small_fs("lr", cost = "sens")
  fs$cross_val$current_run  <- 1L
  fs$cross_val$current_fold <- 1L
  fs <- .fitmodel(fs, create_form("class", "f1"))
  cv  <- fs$cross_val$Run1$Fold1
  tst <- fs$data$class[cv$test_rows]
  prd <- ifelse(cv$test_predicts >= 0.5, "dis", "ctl")
  sens <- sum(prd == "dis" & tst == "dis") / sum(tst == "dis")  # level 2 positive
  spec <- sum(prd == "ctl" & tst == "ctl") / sum(tst == "ctl")
  val  <- .cost(fs)
  expect_equal(val, sens + spec)
  expect_gt(val, 1)                    # better than chance, 1 = 0.5 + 0.5
  expect_equal(small_fs("lr", cost = "spec")$cost_fxn$display_name,
               "Sensitivity + Specificity")
})

test_that("`cost = 'AUC'` is the AUC of the test fold", {
  fs  <- small_fs("lr", cost = "AUC")
  val <- fold_cost(fs)
  expect_equal(fs$cost_fxn$display_name, "AUC")
  expect_true(fs$cost_fxn$maximize)
  expect_gt(val, 0.5)
  expect_lte(val, 1)
  fs <- at_fold(fs)
  fs <- .fitmodel(fs, create_form("class", "f1"))
  cv <- fs$cross_val$Run1$Fold1
  expect_equal(val, libml::calc_auc(fs$data$class[cv$test_rows], cv$test_predicts))
})

test_that("`cost = 'MSE'` is the mean squared error of the test fold", {
  fs <- small_fs("lm", cost = "MSE")
  expect_false(fs$cost_fxn$maximize)
  val <- fold_cost(fs)
  fs  <- .fitmodel(at_fold(fs), create_form("y", "f1"))
  cv  <- fs$cross_val$Run1$Fold1
  expect_equal(val, mean((cv$test_predicts - fs$data$y[cv$test_rows])^2))
  expect_lt(val, var(fs$data$y))     # the model is better than the mean
})

test_that("`cost = 'AUC'` is an error for a fold with a missing prediction", {
  fs <- at_fold(small_fs("lr", cost = "AUC"))
  fs <- .fitmodel(fs, create_form("class", "f1"))
  fs$cross_val$Run1$Fold1$test_predicts[2L] <- NA      # was silently ranked
  expect_error(.cost(fs), "cannot have missing values", fixed = TRUE)
})
