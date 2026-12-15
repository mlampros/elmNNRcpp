
# elm_predict() must use the same leaky-relu alpha as elm_train(): the predictions of a model on its own
# training data then equal its fitted values, and both equal a base-R computation of the hidden layer.

leaky_relu_ref_F3 = function(x, alpha) {
  y = ifelse(x < 0, alpha * x, x)
  dim(y) = dim(x)
  y
}

boston_F3 = function() {
  data(Boston, package = "KernelKnn", envir = environment())
  B = as.matrix(Boston)
  dimnames(B) = NULL
  list(x = B[1:350, -14], y = matrix(B[1:350, 14], ncol = 1), x_new = B[351:506, -14])
}


testthat::test_that("elm_predict on the training data equals the fitted values of a leaky-relu model", {

  d = boston_F3()

  fit = elm_train(d$x, d$y, nhid = 20, actfun = "relu", init_weights = "uniform_negative", bias = TRUE, leaky_relu_alpha = 0.1)

  testthat::expect_equal(elm_predict(fit, d$x), fit$predictions, tolerance = 1e-8)
})


testthat::test_that("elm_predict matches a base-R leaky-relu hidden layer below, at and above every bound of alpha", {

  d = boston_F3()

  # alpha < 0, alpha = 0, 0 < alpha < 1 (near 0, middle, near 1), alpha = 1, alpha > 1
  for (alpha in c(-0.2, 0, 1e-12, 0.01, 0.5, 1 - 1e-12, 1, 2)) {

    fit = elm_train(d$x, d$y, nhid = 20, actfun = "relu", init_weights = "uniform_negative", bias = TRUE, leaky_relu_alpha = alpha)

    testthat::expect_identical(fit$alpha, alpha)

    tmp_tr = fit$inpweight %*% t(d$x) + as.vector(fit$biashid)
    tmp_new = fit$inpweight %*% t(d$x_new) + as.vector(fit$biashid)

    testthat::expect_true(any(tmp_tr < 0) && any(tmp_tr > 0))      # both sides of relu occur

    ref_tr = t(leaky_relu_ref_F3(tmp_tr, alpha)) %*% fit$outweight
    ref_new = t(leaky_relu_ref_F3(tmp_new, alpha)) %*% fit$outweight

    testthat::expect_equal(fit$fitted_values, ref_tr, tolerance = 1e-8)
    testthat::expect_equal(elm_predict(fit, d$x), ref_tr, tolerance = 1e-8)
    testthat::expect_equal(elm_predict(fit, d$x_new), ref_new, tolerance = 1e-8)
  }
})


testthat::test_that("alpha = 0 and other activations predict as before (prediction equals fitted values)", {

  d = boston_F3()

  for (act in c("relu", "sig", "tansig", "purelin")) {

    fit = elm_train(d$x, d$y, nhid = 10, actfun = act, init_weights = "uniform_negative", bias = TRUE, leaky_relu_alpha = 0)

    testthat::expect_identical(fit$alpha, 0)
    testthat::expect_equal(elm_predict(fit, d$x), fit$predictions, tolerance = 1e-8)
  }

  # alpha is ignored by activations other than relu
  f0 = elm_train(d$x, d$y, nhid = 10, actfun = "sig", bias = TRUE, leaky_relu_alpha = 0)
  f1 = elm_train(d$x, d$y, nhid = 10, actfun = "sig", bias = TRUE, leaky_relu_alpha = 0.3)

  testthat::expect_identical(elm_predict(f1, d$x_new), elm_predict(f0, d$x_new))
})


testthat::test_that("a model without the alpha element (saved by an older version) predicts with plain relu", {

  d = boston_F3()

  fit = elm_train(d$x, d$y, nhid = 20, actfun = "relu", init_weights = "uniform_negative", bias = TRUE, leaky_relu_alpha = 0.1)

  old = fit[setdiff(names(fit), "alpha")]

  tmp = fit$inpweight %*% t(d$x_new) + as.vector(fit$biashid)

  testthat::expect_equal(elm_predict(old, d$x_new), t(leaky_relu_ref_F3(tmp, 0)) %*% fit$outweight, tolerance = 1e-8)

  # the first elements keep their positions
  testthat::expect_identical(names(fit)[1:8], c("inpweight", "biashid", "outweight", "actfun", "nhid", "predictions", "fitted_values", "residuals"))
})


testthat::test_that("the formula interface predicts its fitted values with leaky relu", {

  d = boston_F3()

  df = data.frame(d$x, y = as.vector(d$y))

  fit = elm(y ~ ., data = df, nhid = 20, actfun = "relu", init_weights = "uniform_negative", bias = TRUE, leaky_relu_alpha = 0.1)

  testthat::expect_equal(as.vector(predict(fit, newdata = df)), as.vector(fitted(fit)), tolerance = 1e-8)
})


testthat::test_that("leaky-relu training and prediction give the same results with 1 and several threads", {

  testthat::skip_if_not_installed("RhpcBLASctl")

  d = boston_F3()

  old_omp = RhpcBLASctl::omp_get_max_threads()
  old_blas = RhpcBLASctl::blas_get_num_procs()
  on.exit(RhpcBLASctl::omp_set_num_threads(old_omp), add = TRUE)
  on.exit(RhpcBLASctl::blas_set_num_threads(old_blas), add = TRUE)

  run = function(threads) {
    RhpcBLASctl::omp_set_num_threads(threads)
    RhpcBLASctl::blas_set_num_threads(threads)
    fit = elm_train(d$x, d$y, nhid = 20, actfun = "relu", init_weights = "uniform_negative", bias = TRUE, leaky_relu_alpha = 0.1)
    list(f = fit$fitted_values, p = elm_predict(fit, d$x_new))
  }

  r1 = run(1)
  r4 = run(4)

  testthat::expect_equal(r1$f, r4$f, tolerance = 1e-8)
  testthat::expect_equal(r1$p, r4$p, tolerance = 1e-8)
})
