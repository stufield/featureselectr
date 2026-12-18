
# Testing ----
test_that("`beeswarm()` is a boxplot of the values of each model, without `NA`", {
  skip_if_not_installed("ggplot2")
  df <- data.frame(a = c(0.5, 0.6, 0.7, 0.8), b = c(0.6, 0.7, NA, NA),
                   check.names = FALSE)
  p <- beeswarm(df, main = "title", y.lab = "AUC", x.lab = "features",
                notch = FALSE, cols = c("red", "blue"))
  expect_s3_class(p, "ggplot")
  expect_equal(nrow(p$data), 6L)                     # the 2 `NA` are dropped
  expect_equal(levels(p$data$group), c("a", "b"))
  expect_equal(as.character(p$data$group), rep(c("a", "b"), c(4L, 2L)))
  expect_equal(p$data$value, c(0.5, 0.6, 0.7, 0.8, 0.6, 0.7))
  expect_equal(ggplot2::get_labs(p)$title, "title")
  expect_equal(ggplot2::get_labs(p)$y, "AUC")
})

# Setup ----
# 25 folds*runs: the Wilcoxon peaks need at least 10 values
fs_forward  <- suppressMessages(
  Search(small_fs("lr", "forward", runs = 5L, folds = 5L))
)
fs_backward <- suppressMessages(
  Search(small_fs("lr", "backward", runs = 5L, folds = 5L))
)
fs_mse <- suppressMessages(
  Search(small_fs("lm", "forward", cost = "MSE", runs = 5L, folds = 5L))
)

# Search plots ----
test_that("`plot()` of a forward search is the boxes and the means, side by side", {
  skip_if_not_installed("patchwork")
  p <- plot(fs_forward)
  expect_s3_class(p, "patchwork")
  expect_length(p$patches$plots, 1L)        # 2 plots: the 1 patched, and p
  p1 <- p$patches$plots[[1L]]
  expect_equal(ggplot2::get_labs(p1)$x, paste("features added", symbl$arrow_right))
  expect_equal(ggplot2::get_labs(p1)$y, "AUC")
  # 1 box for each of the 3 steps, with the 25 values of the folds*runs
  expect_equal(nrow(p1$data), 3L * 25L)
  # the boxes are in the order of the features added
  expect_equal(levels(p1$data$group),
               fs_forward$cross_val$search_progress$cumul_features)
  expect_equal(ggplot2::get_labs(p)$y, "AUC")
  expect_equal(nrow(p$data), 3L)                     # the 3 steps
  expect_equal(p$data$step, 1:3)
  expect_true("Peak" %in% p$data$id)                 # the best model is marked
  expect_true(all(p$data$id %in% c("Peak", "1*se", "1.96*se", "Features")))
})

test_that("`plot()` of a backward search is the boxes and the means, side by side", {
  skip_if_not_installed("patchwork")
  p <- plot(fs_backward)
  expect_s3_class(p, "patchwork")
  p1 <- p$patches$plots[[1L]]
  expect_equal(ggplot2::get_labs(p1)$x, paste("features removed", symbl$arrow_right))
  expect_equal(nrow(p1$data), 4L * 25L)              # all + 3 features
  expect_equal(nrow(p$data), 4L)
})

test_that("`plot()` can render a search of a cost to minimize", {
  skip_if_not_installed("patchwork")
  p <- plot(fs_mse)
  expect_s3_class(p, "patchwork")
  expect_equal(ggplot2::get_labs(p$patches$plots[[1L]])$y, "MSE")
  expect_no_error(suppressWarnings(ggplot2::ggplotGrob(p)))
})

test_that("`plot()` needs a completed search, and at least 10 values per step", {
  skip_if_not_installed("patchwork")
  expect_error(plot(small_fs("lr")), "Feature selection has not yet been performed")
  fs <- suppressMessages(Search(small_fs("lr", runs = 2L, folds = 2L)))
  expect_error(plot(fs), "Normal approximation of Wilcoxon Signed Rank")
})

# Cross-validation plot ----
test_that("`plot_cross()` shows the prevalence of the class in each fold", {
  skip_if_not_installed("dplyr")
  skip_if_not_installed("tidyr")
  skip_if_not_installed("tibble")
  fs <- small_fs("lr", runs = 2L, folds = 4L, stratify = TRUE)
  p  <- plot_cross(fs)
  expect_s3_class(p, "ggplot")
  expect_equal(nrow(p$data), 2L * 4L * 2L)             # runs*folds*(test, train)
  expect_setequal(p$data$group, c("test", "training"))
  expect_equal(ggplot2::get_labs(p)$title, "Prevalence of 'ctl' in Cross-Folds")
  # a stratified fold has the prevalence of the full set: 50%
  expect_true(all(abs(p$data$prop - 0.5) < 0.1))
  expect_no_error(suppressWarnings(ggplot2::ggplotGrob(p)))
})

test_that("`plot_cross()` is an error for a response that is not binary", {
  skip_if_not_installed("dplyr")
  skip_if_not_installed("tidyr")
  skip_if_not_installed("tibble")
  expect_error(plot_cross(small_fs("lm")),
               "`plot_cross()` is not implemented for a continuous response.",
               fixed = TRUE)
  d <- small_data()
  d$class <- "a"
  fs <- small_fs("lm", data = d)
  fs$model_type$response <- "class"
  expect_error(plot_cross(fs), "Incompatible levels of the `response`",
               fixed = TRUE)
})
