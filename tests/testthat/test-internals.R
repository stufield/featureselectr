
# Testing ----
test_that("`parallel_setup()` is 1 core with no message, and checks the input", {
  expect_equal(parallel_setup(1L), 1L)
  expect_equal(parallel_setup(1), 1L)         # a whole number is fine
  expect_silent(parallel_setup(1L))
  for ( bad in list(0L, -1L, 1.5, NA_integer_, "2", c(2L, 3L), NULL) ) {
    expect_error(parallel_setup(bad), "`num_cores` must be a single whole number",
                 fixed = TRUE)
  }
})

test_that("`parallel_setup()` uses the cores of a Linux or macOS system", {
  for ( sys in c("x86_64, linux-gnu", "aarch64, darwin20") ) {
    expect_message(res <- parallel_setup(3L, sys),
                   "Using 3 CPU cores for parallel processing.")
    expect_equal(res, 3L)
    expect_type(res, "integer")
  }
})

test_that("`parallel_setup()` falls back to 1 core on Windows, and errors on others", {
  expect_message(
    expect_message(res <- parallel_setup(4L, "x86_64, mingw32"),
                   "Parallel processing is not supported on Windows"),
    "Setting `num_cores = 1L` and continuing in serial."
  )
  expect_equal(res, 1L)
  expect_error(parallel_setup(4L, "sparc, solaris"),
               "Unknown operating system: 'sparc, solaris'", fixed = TRUE)
  expect_equal(parallel_setup(1L, "sparc, solaris"), 1L)  # serial: no check
})

test_that("`Search()` is an error for `num_cores = 0`", {
  out <- capture.output(
    expect_error(Search(small_fs(), num_cores = 0L),
                 "`num_cores` must be a single whole number >= 1.", fixed = TRUE)
  )
})

test_that("`check_pkg()` is silent for installed packages, and names those missing", {
  expect_invisible(check_pkg("stats", "to test"))
  expect_equal(check_pkg(c("stats", "utils"), "to test"), c("stats", "utils"))
  expect_error(check_pkg("notapkgxyz", "to plot a search"),
               "The 'notapkgxyz' package must be installed to plot a search.",
               fixed = TRUE)
  expect_error(check_pkg(c("stats", "notapkgxyz", "nopkg2"), "to test"),
               "The 'notapkgxyz', 'nopkg2' packages must be installed to test.",
               fixed = TRUE)
})

test_that("`.onLoad()` registers the internal S3 methods", {
  expect_no_error(.onLoad())
  expect_true(is.function(getS3method(".cost", "fs_auc", envir = asNamespace("featureselectr"))))
  expect_true(is.function(getS3method(".fitmodel", "fs_nb", envir = asNamespace("featureselectr"))))
})

test_that("`register_s3_method()` checks its input", {
  expect_error(register_s3_method(1, ".cost", "fs_auc"), "is.character(pkg)",
               fixed = TRUE)
  expect_error(register_s3_method("featureselectr", c(".a", ".b"), "fs_auc"),
               "length(generic) == 1L", fixed = TRUE)
  expect_error(register_s3_method("featureselectr", ".cost", "fs_auc", fun = 1),
               "is.function(fun)", fixed = TRUE)
  expect_no_error(
    register_s3_method("featureselectr", ".cost", "fs_auc", fun = .cost.fs_auc)
  )
})
