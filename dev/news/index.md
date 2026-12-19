# Changelog

## featureselectr (development version)

### Breaking changes ⚠️

No function is removed or renamed, and no signature changes. These calls
used to run (or to give a wrong result) and now give a different result
or an error:

| Call | Before | Now |
|----|----|----|
| `feature_selection(cost = "R2")`, then [`Search()`](https://stufield.github.io/featureselectr/dev/reference/Search.md) | Error “no applicable method for ‘.cost’”, for every model | Runs |
| `feature_selection(cost = "CCC")`, then [`Search()`](https://stufield.github.io/featureselectr/dev/reference/Search.md) | Error “values must be length 1, but FUN(X\[\[1\]\]) result is length 4” | Runs |
| A `cost` that does not fit the model, e.g. the default `"AUC"` with [`model_type_lm()`](https://stufield.github.io/featureselectr/dev/reference/model_type.md), or `"MSE"` with [`model_type_lr()`](https://stufield.github.io/featureselectr/dev/reference/model_type.md) | Object created; error deep inside [`Search()`](https://stufield.github.io/featureselectr/dev/reference/Search.md) (“`truth` is not binary”, “‘y’ must be a numeric vector”, …) | Error when the object is created, that lists the costs to choose from |
| A logistic regression or naive Bayes with a response of 3 or more classes | Error “`truth` is not binary” in [`Search()`](https://stufield.github.io/featureselectr/dev/reference/Search.md) | Error when the object is created |
| `candidate_features` that is `character(0)`, not in `data`, duplicated, or the response | Accepted; error in a model fit, or a search with no feature | Error |
| `runs`, `folds` or `random_seed` that is `0`, `NA`, `1.5`, a vector, … or `folds` \> `nrow(data)` | Accepted; empty or non-sense folds, or an error in [`Search()`](https://stufield.github.io/featureselectr/dev/reference/Search.md) | Error |
| `stratify` or `bootstrap` that is `NA` or `NULL`; `strat_column` that is not a column | Accepted or error in `if ()` | Error |
| `bootstrap = TRUE` | Ignored: the data were set up in cross-validation folds, with no message | Error: not implemented |
| `data` that is a matrix (and not a data frame) | Error “The column ‘x’ is not in `names(data)`” | Error “Wrong data type for `data =` argument” |
| `data` that is a tibble with non-syntactic names (`"my feature"`) | Names changed to `my.feature` | Names kept |
| `model_type_*(response)` that is not a single string; `search_type_*(display_name)` that is not; `search_type_forward_model(max_steps)` of `0L`, `NA` or `1:2` | Accepted | Error |
| `Search(num_cores = 0)`, or `num_cores = 2` (a whole double) | Error from `mclapply()` (“‘mc.cores’ must be \>= 1”), or “must be an integer value” | Error for `0`; `2` is accepted |
| `update(fs, 3L)` (argument not named) | Error “subscript out of bounds” | Error “All arguments to [`update()`](https://rdrr.io/r/stats/update.html) must be named” |
| [`plot()`](https://rdrr.io/r/graphics/plot.default.html) or [`get_fs_features()`](https://stufield.github.io/featureselectr/dev/reference/get_fs_features.md) of an object with no search | Error with an empty message, after 2 lines that were printed | Error with the message |
| [`plot()`](https://rdrr.io/r/graphics/plot.default.html) and [`get_fs_features()`](https://stufield.github.io/featureselectr/dev/reference/get_fs_features.md) of a search with `cost = "MSE"` | The “peak” and the `features_*` were those of the model with the *maximum* MSE (the worst) | Those of the minimum |
| [`plot_cross()`](https://stufield.github.io/featureselectr/dev/reference/setup_cross.md) with a continuous response | Message, then “CONTINUOUS RESPONSES INCOMPLETE!” | Error “is not implemented for a continuous response” |
| [`setup_cross_strat()`](https://stufield.github.io/featureselectr/dev/reference/setup_cross.md) with a class that has too few samples | The table of counts was printed, then the error | The counts are in the message of the error |
| [`predict()`](https://rdrr.io/r/stats/predict.html) of the internal naive Bayes model (S3 class `fs_bayes`) | Registered S3 method, of `.fit_nb()`, a copy of that of `libml` | Removed: the model is that of [`libml::fit_nb()`](https://rdrr.io/pkg/libml/man/fit_nb.html) (class `libml_nb`) |
| A missing value in the test predictions of a fold, with `cost = "AUC"` | [`Search()`](https://stufield.github.io/featureselectr/dev/reference/Search.md) ran, with an `NA` cost for that fold | Error “cannot have missing values”, from [`libml::calc_auc()`](https://rdrr.io/pkg/libml/man/calc_auc.html) |

### Bugs 🐛

- `cost = "R2"` and `cost = "CCC"` could not run (see the table). The
  class of the R2 cost did not match its method, and the CCC cost
  returned the list of
  [`helpr::calc_ccc()`](https://stufield.github.io/helpr/reference/calc_ccc.html).
- The cross-validation sampled a row at random when 1 row was left to
  sample: `sample(x, 1)` samples from `1:x` for a single number. A row
  was then tested twice, and another not at all (e.g. 7 rows in 5 folds,
  or a class of 3 in 3 folds). The folds are the same as before for the
  same seed, except where this happened.
- A linear regression of a response that is not numeric failed:
  `numeric(x)` for `as.numeric(x)`.
- The peaks of [`plot()`](https://rdrr.io/r/graphics/plot.default.html)
  and
  [`get_fs_features()`](https://stufield.github.io/featureselectr/dev/reference/get_fs_features.md)
  were of the maximum of the cost also when it is minimized (`"MSE"`).
- [`get_fs_features()`](https://stufield.github.io/featureselectr/dev/reference/get_fs_features.md)
  failed when no model is within (SE of 0) or outside (all models
  within) the standard error of the best model. It is then the best
  model (forward), or the smallest model (backward).
- The naive Bayes model is that of `libml` (see Dependencies). The copy
  made the names of the levels syntactic (`X0`, `X1` for the levels `0`,
  `1`), so
  [`Search()`](https://stufield.github.io/featureselectr/dev/reference/Search.md)
  failed for a response with numeric levels.
- [`print()`](https://rdrr.io/r/base/print.html) of a `feature_select`
  took the response from a field that does not exist; the count of the
  features is unchanged.

### Input checks

- [`feature_selection()`](https://stufield.github.io/featureselectr/dev/reference/feature_selection.md)
  checks `data`, `candidate_features`, `runs`, `folds`, `random_seed`,
  `stratify`, `bootstrap`, `strat_column`, and that the `cost` and the
  response fit the `model_type`. The `model_type_*()` and
  `search_type_*()` functions check their arguments.
- `bootstrap` was documented but never used. It is documented as not
  implemented, and an error for `TRUE`. Implementing it is open.
- `Search(num_cores)` is a number \>= 1, and
  [`update()`](https://rdrr.io/r/stats/update.html) needs named
  arguments.

### Dependencies 📦

- `libml` is in `Imports`, as are `dplyr`, `tidyr` and `tibble` (used
  unconditionally; before, in `Suggests`). The naive Bayes model
  ([`libml::fit_nb()`](https://rdrr.io/pkg/libml/man/fit_nb.html)) and
  [`libml::calc_auc()`](https://rdrr.io/pkg/libml/man/calc_auc.html)
  were copied here to avoid the dependency: use them, and remove the
  copies and their tests.
  [`predict()`](https://rdrr.io/r/stats/predict.html) of `libml` is a
  tibble, so the probability of the 2nd class is taken with `[[`.
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) of a search
  says to install `patchwork`, which stays in `Suggests`, when it is
  missing.
- `is_seq()` is a copy of the 1-line function of `helpr`, which is not
  exported and was fetched with
  [`getFromNamespace()`](https://rdrr.io/r/utils/getFromNamespace.html).
- Remove the unused internal `.stripLMC()` (a copy of
  [`libml::stripLMC()`](https://rdrr.io/pkg/libml/man/stripLMC.html))
  and the check for the `parallel` package, which is part of R.

### Tests 🧪

- Coverage is 99%, from 31%. The new `small_fs()` helper makes a quick
  `feature_select` object for every model type, search and cost.
- The `lintr` test, which failed, passes.
- `tests/spelling.R` is skipped in the `covr` run, where the package
  source cannot be found, and the `test-coverage` workflow passes
  `CODECOV_TOKEN` to the upload (Codecov rejects a tokenless upload).
  The secret must be set in the repository settings.
- The tests no longer write `tests/testthat/Rplots.pdf`: it was
  committed by mistake, is removed, and `Rplots.pdf` is in `.gitignore`.

## featureselectr 0.0.2

- Intermediate release to allow tag for download

## featureselectr 0.0.1.9001

- Future development … mostly internal and documentation

## featureselectr 0.0.1

- Initial Release!
