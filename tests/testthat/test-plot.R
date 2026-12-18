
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
