
# Setup ----
nb_data <- function() {
  d <- small_data()
  d$bin <- factor(as.integer(d$class) - 1L)     # the levels "0" and "1"
  d
}

# Testing ----
test_that("`predict()` of naive Bayes keeps the levels as the column names", {
  d   <- nb_data()
  fit <- .fit_nb(bin ~ f1 + f2, data = d[, c("bin", "f1", "f2")])
  p   <- predict(fit, d[1:5, ])
  expect_s3_class(p, "data.frame")
  expect_named(p, c("0", "1"))               # was "X0" "X1"
  expect_equal(nrow(p), 5L)
  expect_equal(rowSums(p), rep(1, 5L), ignore_attr = TRUE)
  expect_equal(rownames(p), as.character(1:5))
})

test_that("`predict()` of naive Bayes works for a single row, and the 'class' type", {
  d   <- nb_data()
  fit <- .fit_nb(bin ~ f1, data = d[, c("bin", "f1")])
  p1  <- predict(fit, d[1L, ])
  expect_equal(dim(p1), c(1L, 2L))
  cls <- predict(fit, d[1:6, ], type = "class")
  expect_s3_class(cls, "factor")
  expect_equal(levels(cls), c("0", "1"))
  expect_length(cls, 6L)
  expect_equal(predict(fit, d[1:6, ], type = "posterior"),
               predict(fit, d[1:6, ], type = "raw"))
})

test_that("naive Bayes searches a response that is numeric 0/1", {
  d <- small_data()
  d$class <- as.integer(d$class) - 1L        # factor() makes the levels "0", "1"
  fs <- suppressMessages(Search(small_fs("nb", data = d)))
  expect_true(fs$search_complete)
  expect_equal(fs$cross_val$search_progress$cumul_features[1L], "f1")
})

test_that("`predict()` of naive Bayes names the features missing from `newdata`", {
  d   <- nb_data()
  fit <- .fit_nb(bin ~ f1 + f2, data = d[, c("bin", "f1", "f2")])
  expect_error(predict(fit, d[1:3, c("f1", "f3")]),
               "The features of the model are not in `newdata`: 'f2'",
               fixed = TRUE)           # was "All features must be numeric."
  expect_error(predict(fit, d[1:3, c("f3", "class")]),
               "No common features between `model` and `newdata`.", fixed = TRUE)
  d$f2 <- as.character(d$f2)
  expect_error(predict(fit, d[1:3, ]), "All features must be numeric.",
               fixed = TRUE)
})
