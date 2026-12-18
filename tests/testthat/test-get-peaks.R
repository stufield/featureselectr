
# Setup ----
vec <- c(1:5, seq(5, 3, by = -0.5))

# Testing ----
test_that("`get_peak_se()` forward generates correct indices", {
  withr::local_seed(101)
  tabl0 <- lapply(seq(1, 2, length = 10), function(.x) rnorm(10, mean = .x)) |>
    data.frame() |> setNames(1:10)
  tabl1 <- lapply(vec, function(.x) rnorm(20, mean = .x)) |>
    data.frame() |> setNames(1:10)
  idx0 <- get_peak_se(tabl0)
  idx1 <- get_peak_se(tabl1)
  expect_type(idx0, "integer")
  expect_type(idx1, "integer")
  expect_equal(idx0, c(max = 9L, p0.05 = 8L, p0.001 = 7L))
  expect_equal(idx1, c(max = 6L, p0.05 = 4L, p0.001 = 4L))
})

test_that("`get_peak_se()` backward generates correct indices", {
  withr::local_seed(101)
  tabl2 <- lapply(rev(vec), function(.x) rnorm(20, mean = .x)) |>
    data.frame() |> setNames(1:10)
  idx2 <- get_peak_se(tabl2, "backward")
  expect_type(idx2, "integer")
  expect_equal(idx2, c(max = 5L, p0.05 = 7L, p0.001 = 7L))
})


# Wilcox ----
test_that("`get_peak_wilcox()` forward generates correct indices", {
  withr::local_seed(101)
  tabl0 <- lapply(seq(1, 2, length = 10), function(.x) rnorm(10, mean = .x)) |>
    data.frame() |> setNames(1:10)
  tabl1 <- lapply(vec, function(.x) rnorm(20, mean = .x)) |>
    data.frame() |> setNames(1:10)
  expect_s3_class(tabl1, "data.frame")
  idx0 <- get_peak_wilcox(tabl0)
  idx1 <- get_peak_wilcox(tabl1)
  expect_type(idx0, "integer")
  expect_type(idx1, "integer")
  expect_equal(idx0, c(max = 9L, p0.05 = 7L))
  expect_equal(idx1, c(max = 6L, p0.05 = 4L, p0.001 = 4L))
})

test_that("`get_peak_wilcox()` backward generates correct indices", {
  withr::local_seed(101)
  tabl2 <- lapply(rev(vec), function(.x) rnorm(20, mean = .x)) |>
    data.frame() |> setNames(1:10)
  idx2 <- get_peak_wilcox(tabl2, "backward")
  expect_type(idx2, "integer")
  expect_equal(idx2, c(max = 5L, p0.05 = 7L, p0.001 = 7L))
})


# Minimize ----
test_that("the peaks of a cost to minimize are those of its negative", {
  withr::local_seed(101)
  tabl <- lapply(vec, function(.x) rnorm(20, mean = .x)) |>
    data.frame() |> setNames(1:10)
  neg  <- -tabl
  expect_equal(get_peak_se(neg, maximize = FALSE), get_peak_se(tabl))
  expect_equal(get_peak_wilcox(neg, maximize = FALSE), get_peak_wilcox(tabl))
  expect_equal(get_peak_se(neg, "backward", maximize = FALSE),
               get_peak_se(tabl, "backward"))
  expect_equal(get_peak_wilcox(neg, "backward", maximize = FALSE),
               get_peak_wilcox(tabl, "backward"))
  # and the peak is not that of the maximum
  expect_false(get_peak_se(neg)[["max"]] == get_peak_se(tabl)[["max"]])
})
