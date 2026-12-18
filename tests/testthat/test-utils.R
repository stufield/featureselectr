
# Testing ----
test_that("`is_seq()` and `get_seq()` recognise and shorten SOMAmer sequence IDs", {
  ids <- c("seq.2802.68", "seq.9251.29", "seq.10000.28", "seq.4914.10.3", "foo")
  expect_equal(is_seq(ids), c(TRUE, TRUE, TRUE, TRUE, FALSE))
  expect_equal(get_seq(ids[1:3]), c("2802-68", "9251-29", "10000-28"))
  expect_equal(get_seq("foo"), "foo")
  expect_equal(is_seq(character(0)), logical(0))
  expect_equal(is_seq(ids), helpr:::is_seq(ids))   # the same as that of `helpr`
})

test_that("`calc_auc()` is the AUC, never below 0.5", {
  truth <- factor(rep(c("a", "b"), each = 5L))
  expect_equal(calc_auc(truth, c(1:5, 6:10)), 1)           # perfect
  expect_equal(calc_auc(truth, c(6:10, 1:5)), 1)           # perfect, reversed
  expect_equal(calc_auc(truth, rep(1, 10L)), 0.5)          # ties
  expect_equal(calc_auc(rep(c("a", "b"), 5L), c(1:5, 6:10)),
               calc_auc(factor(rep(c("a", "b"), 5L)), c(1:5, 6:10)))  # not a factor
  # the 7 of `a` is above 2 of the 5 of `b`: 2 of 25 pairs are inverted
  expect_equal(calc_auc(truth, c(1, 2, 3, 4, 7, 5, 6, 8, 9, 10)), 23 / 25)
})

test_that("`calc_auc()` is an error for a response that is not binary", {
  expect_error(calc_auc(factor(c("a", "b", "c")), 1:3),
               "`truth` is not binary.", fixed = TRUE)
  expect_error(calc_auc(factor(rep("a", 3L)), 1:3),
               "`truth` is not binary.", fixed = TRUE)
})

test_that("`calc_CI95()` is the mean and the 95% interval of the mean", {
  x   <- c(0.6, 0.7, 0.8, 0.9)
  res <- calc_CI95(x)
  se  <- sd(x) / 2
  expect_s3_class(res, "data.frame")
  expect_named(res, c("lower", "mean", "upper"))
  expect_equal(res$mean, 0.75)
  expect_equal(res$lower, 0.75 - 1.96 * se)
  expect_equal(res$upper, 0.75 + 1.96 * se)
})

test_that("`get_run()` and `get_fold()` need the current run and fold", {
  x <- list(cross_val = list(current_run = 2L, current_fold = 3L))
  expect_equal(get_run(x), "Run2")
  expect_equal(get_fold(x), "Fold3")
  expect_error(get_run(list(cross_val = list())),
               "Invalid current *run*", fixed = TRUE)
  expect_error(get_fold(list(cross_val = list())),
               "Invalid current *fold*", fixed = TRUE)
})
