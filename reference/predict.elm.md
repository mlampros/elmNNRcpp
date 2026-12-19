# Predict with elm

Wrapper for
[`elm_predict`](https://mlampros.github.io/elmNNRcpp/reference/elm_predict.md).

## Usage

``` r
# S3 method for class 'elm'
predict(object, newdata, type = c("class", "prob", "raw"), ...)
```

## Arguments

- object:

  elm model fitted with
  [`elm`](https://mlampros.github.io/elmNNRcpp/reference/elm.md).

- newdata:

  data.frame with the new data. Factor and character predictors are
  coded with the levels seen in training; a level not seen in training
  gives an error.

- type:

  only used with classification, can be either "class", "prob", "raw",
  which are class (vector), probability (matrix) or the output of the
  elm function (matrix).

- ...:

  not used

## Value

predicted values
