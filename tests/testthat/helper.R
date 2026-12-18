
# set up a general sample feature_select object
data <- wranglr::simdata
data$class_response <- factor(data$class_response)

fs_obj <- feature_selection(
  data, candidate_features = helpr:::get_analytes(data),
  model_type  = model_type_lr("class_response"),
  search_type = search_type_forward_model("Feature Selection Algorithm", 15L),
  runs = 5L, folds = 5L
)


# A small, quick `feature_select` object to test the pieces of the framework.
#   `f1` is informative for the binary response `class` (and is the
#   continuous response `y` plus noise); `f2` and `f3` are noise.
small_data <- function(n = 40L) {
  withr::with_seed(1L, {
    d <- data.frame(
      class = factor(rep(c("ctl", "dis"), length.out = n)),
      f1    = rnorm(n),
      f2    = rnorm(n),
      f3    = rnorm(n)
    )
  })
  d$f1 <- d$f1 + 2 * (as.numeric(d$class) - 1)
  withr::with_seed(2L, d$y <- d$f1 + rnorm(n, sd = 0.5))
  d
}

small_fs <- function(model = c("lr", "nb", "lm"),
                     search = c("forward", "backward"),
                     cost = NULL, data = small_data(), runs = 2L, folds = 2L,
                     features = c("f1", "f2", "f3"), ...) {
  model  <- match.arg(model)
  search <- match.arg(search)
  resp   <- ifelse(model == "lm", "y", "class")
  cost   <- cost %||% ifelse(model == "lm", "MSE", "AUC")
  mt <- switch(model,
               lr = model_type_lr(resp),
               nb = model_type_nb(resp),
               lm = model_type_lm(resp))
  st <- switch(search,
               forward  = search_type_forward_model(max_steps = 3L),
               backward = search_type_backward_model())
  feature_selection(data, features, mt, st, cost = cost,
                    runs = runs, folds = folds, ...)
}


# One fold of one run of a `feature_select` object, as `Search()` sets it
at_fold <- function(fs, run = 1L, fold = 1L) {
  fs$cross_val$current_run  <- run
  fs$cross_val$current_fold <- fold
  fs
}
