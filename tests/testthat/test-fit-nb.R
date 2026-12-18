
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

# `.fit_nb()` ----
test_that("`.fit_nb()` fits the mean and sd of each feature in each class", {
  d   <- nb_data()
  fit <- .fit_nb(bin ~ f1 + f2, data = d[, c("bin", "f1", "f2")])
  expect_s3_class(fit, "fs_bayes")
  expect_equal(fit$levels, c("0", "1"))
  expect_equal(fit$response, "bin")
  expect_equal(c(fit$apriori), c(`0` = 20L, `1` = 20L), ignore_attr = TRUE)
  expect_named(fit$tables, c("f1", "f2"))
  # the robust fit of `helpr`, not the mean
  expect_equal(unname(fit$tables$f1["0", ]), unname(helpr::fit_gauss(d$f1[d$bin == "0"])))
  expect_equal(unname(fit$tables$f1["1", ]), unname(helpr::fit_gauss(d$f1[d$bin == "1"])))
  expect_false(fit$data)                      # no data kept
  keep <- .fit_nb(bin ~ f1, data = d[, c("bin", "f1")], keep.data = TRUE)
  expect_equal(names(keep$data), c("f1", "bin"))
})

test_that("`.fit_nb()` handles integer features, and keeps `mad` and `laplace`", {
  d <- nb_data()
  d$int <- rep(1:4, length.out = nrow(d))
  fit <- .fit_nb(bin ~ f1 + int, data = d[, c("bin", "f1", "int")])
  expect_equal(colnames(fit$tables$int), c("mu", "sigma"))
  expect_equal(as.vector(fit$tables$int[, "mu"]),        # integers: the mean
               as.vector(tapply(d$int, d$bin, mean)))
  robust <- .fit_nb(bin ~ f1, data = d[, c("bin", "f1")], mad = TRUE)
  plain  <- .fit_nb(bin ~ f1, data = d[, c("bin", "f1")])
  expect_false(isTRUE(all.equal(robust$tables, plain$tables)))
})

test_that("`.fit_nb()` checks its input", {
  d <- nb_data()
  expect_error(.fit_nb(bin ~ f1, data = as.matrix(d[, c("f1", "f2")])),
               "handles data frames only", fixed = TRUE)
  expect_error(.fit_nb(d$f1, d$bin), "appears to be a vector", fixed = TRUE)
  expect_warning(.fit_nb(d[, c("f1", "f2")], as.character(d$bin)),
                 "methods will perform better if `y` is a factor", fixed = TRUE)
  x <- structure(d[, c("f1", "bin")], response_var = "bin")
  expect_error(.fit_nb(x, d$bin), "The variable 'bin' is included in the predictors",
               fixed = TRUE)
  fit <- .fit_nb(as.matrix(d[, c("f1", "f2")]), d$bin)        # a matrix is fine
  expect_s3_class(fit, "fs_bayes")
})

test_that("`predict()` of naive Bayes uses the `threshold` for the likelihoods", {
  d   <- nb_data()
  fit <- .fit_nb(bin ~ f1 + f2, data = d[, c("bin", "f1", "f2")])
  p   <- predict(fit, d[1:10, ])
  p2  <- predict(fit, d[1:10, ], threshold = 0.2)
  expect_false(isTRUE(all.equal(p, p2)))
  expect_error(predict(fit, d[1:3, ], threshold = 1L),
               "`threshold` must be a scalar double.", fixed = TRUE)
})

test_that("`.check_nb_bias()` names the features that dominate the likelihood", {
  ok <- log(matrix(c(0.2, 0.3, 0.25, 0.35), 2L,
                   dimnames = list(c("0", "1"), c("a", "b"))))
  expect_invisible(.check_nb_bias(ok))
  expect_null(.check_nb_bias(ok))
  bad <- ok
  bad[, "b"] <- c(-3e4, -4e4)           # >= 1e4 times the log-likelihood of `a`
  expect_equal(.check_nb_bias(bad), "b")
  expect_null(.check_nb_bias(bad, max_lr = 1e6))
})

test_that("`.check_nb_bias()` is not an error for a likelihood of 0 (log = -Inf)", {
  # 0/0 in the ratio was `NaN`: "missing value where TRUE/FALSE needed"
  zero <- log(matrix(c(0, 0, 0, 0), 2L,
                     dimnames = list(c("0", "1"), c("a", "b"))))
  expect_no_error(res <- .check_nb_bias(zero))
  expect_null(res)
})

test_that("`predict()` of naive Bayes warns of features that dominate", {
  d <- nb_data()
  d$k <- ifelse(d$bin == "1", 2, 1)            # a constant in each class
  fit <- .fit_nb(bin ~ f1 + k, data = d[, c("bin", "f1", "k")])
  nd  <- d[1:2, ]
  nd$k <- c(1.5, 1.2)
  warns <- testthat::capture_warnings(predict(fit, nd))
  expect_match(warns, "Features heavily influencing the Bayes likelihood: 'k'",
               fixed = TRUE)
})

test_that("`predict()` of naive Bayes is not an error far from the data", {
  # the density is 0 for both classes: `NaN` ratios were an error in an `if ()`
  d   <- nb_data()
  fit <- .fit_nb(bin ~ f1 + f2, data = d[, c("bin", "f1", "f2")])
  far <- d[1:3, ]
  far$f1 <- c(1e3, -1e3, 1e4)
  expect_no_error(p <- suppressWarnings(predict(fit, far)))
  expect_false(anyNA(p))
  expect_equal(rowSums(p), rep(1, 3L), ignore_attr = TRUE)
  expect_true(all(p == 0 | p == 1))             # all of it to 1 class
  cls <- suppressWarnings(predict(fit, far, type = "class"))
  expect_false(anyNA(cls))
})

test_that("`predict()` of naive Bayes with many features does not underflow", {
  withr::local_seed(1L)
  many <- as.data.frame(matrix(rnorm(40L * 60L), 40L, 60L))
  many$bin <- nb_data()$bin
  fit <- .fit_nb(bin ~ ., data = many)
  new <- many[1:3, -61L] * 4
  p   <- suppressWarnings(predict(fit, new))
  expect_false(anyNA(p))
  expect_equal(rowSums(p), rep(1, 3L), ignore_attr = TRUE)
})
