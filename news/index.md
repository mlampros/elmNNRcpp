# Changelog

## elmNNRcpp 1.0.6

CRAN release: 2026-12-18

- The ‘satlins’ activation function now clips values to -1 and to 1 at
  the same time. Before, values below -1 were left unchanged whenever
  any value of the hidden layer was 1 or more. Results of models trained
  with `actfun = 'satlins'` can change.
- The ‘tribas’ (triangular basis) activation function now returns 0 for
  values below -1 or above 1, as in the original ‘elmNN’ package.
  Before, these values were left unchanged. Results of models trained
  with `actfun = 'tribas'` can change.
- [`elm_predict()`](https://mlampros.github.io/elmNNRcpp/reference/elm_predict.md)
  (and [`predict()`](https://rdrr.io/r/stats/predict.html) of the
  formula interface) now uses the `leaky_relu_alpha` of the trained
  model. Before, predictions of a model trained with `actfun = 'relu'`
  and `leaky_relu_alpha` other than 0 used plain relu, so they did not
  match the fitted values. The model returned by
  [`elm_train()`](https://mlampros.github.io/elmNNRcpp/reference/elm_train.md)
  has a new last element `alpha`; models saved by older versions have
  none and predict with plain relu, as before. Predictions of leaky-relu
  models change.
- [`predict()`](https://rdrr.io/r/stats/predict.html) of the formula
  interface
  ([`elm()`](https://mlampros.github.io/elmNNRcpp/reference/elm.md)) now
  codes factor and character predictors of `newdata` with the levels and
  contrasts seen in training, as
  [`predict.lm()`](https://rdrr.io/r/stats/predict.lm.html) does.
  Before, the dummy columns were built from the values in `newdata`
  alone: predicting a single row or a subset of the levels failed, and a
  level not seen in training silently shifted the predictions of other
  levels. A level not seen in training is now an error that names the
  variable and the level. Models fitted by older versions predict as
  before. Results change only for inputs that failed or were wrong.

## elmNNRcpp 1.0.5

CRAN release: 2025-09-15

- I updated the `Makevars` and `Makevars.win` files by adding
  `-DARMA_USE_CURRENT` (see issue:
  <https://github.com/RcppCore/RcppArmadillo/issues/476>)
- I removed the `-mthreads` compilation option from the “Makevars.win”
  file
- I removed the “CXX_STD = CXX11” from the “Makevars” files, and the
  “\[\[Rcpp::plugins(cpp11)\]\]” from the “utils.cpp” file due to the
  following NOTE from CRAN, “NOTE Specified C++11: please drop
  specification unless essential” (see also:
  <https://www.tidyverse.org/blog/2023/03/cran-checks-compiled-code/#note-regarding-systemrequirements-c11>)

## elmNNRcpp 1.0.4

CRAN release: 2022-01-28

- A formula interface was added through function `elm` (see
  <https://github.com/mlampros/elmNNRcpp/pull/4>)

## elmNNRcpp 1.0.3

CRAN release: 2021-05-04

- I’ve added the *CITATION* file in the *inst* directory listing all
  papers and software used in the *elmNNRcpp* package

## elmNNRcpp 1.0.2

CRAN release: 2020-06-13

- I fixed the documentation of the *‘normal_gaussian’* weights (see
  issue: *<https://github.com/mlampros/elmNNRcpp/issues/1>*)
- I fixed the *‘uniform_negative’* distribution (see issue:
  *<https://github.com/mlampros/elmNNRcpp/issues/2>*)

## elmNNRcpp 1.0.1

CRAN release: 2018-07-21

I added the *Github repository Url* and the *BugReports Url* in the
DESCRIPTION file.

## elmNNRcpp 1.0.0

CRAN release: 2018-07-05
