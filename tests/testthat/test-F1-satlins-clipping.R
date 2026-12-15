# satlins must clip to [-1, 1] on both sides at once
# reference: the archived elmNN package, inst/elmNN/R/satlins.R

satlins_ref_F1 = function(x) {
  y = ifelse(x >= 1, 1, ifelse(x <= -1, -1, x))
  dim(y) = dim(x)
  y
}


testthat::test_that("satlins clips to -1 and to 1 in the same matrix", {

  x = matrix(c(2, -2, 0.5), nrow = 1)

  testthat::expect_identical(satlins(x), matrix(c(1, -1, 0.5), nrow = 1))
})


testthat::test_that("satlins matches the reference below, at and above every bound", {

  # x < -1, x = -1, -1 < x < 1, x = 1, x > 1 (and values just next to the bounds)
  vals = c(-1e10, -2, -1 - 1e-12, -1, -1 + 1e-12, -0.5, 0, 0.5, 1 - 1e-12, 1, 1 + 1e-12, 2, 1e10)

  x = matrix(vals, nrow = 1)

  res = satlins(x)

  testthat::expect_identical(res, satlins_ref_F1(x))
  testthat::expect_identical(as.vector(res), c(-1, -1, -1, -1, -1 + 1e-12, -0.5, 0, 0.5, 1 - 1e-12, 1, 1, 1, 1))

  # each region alone (only one side present) gives the same values
  for (i in seq_along(vals)) {
    testthat::expect_identical(satlins(matrix(vals[i])), satlins_ref_F1(matrix(vals[i])))
  }
})


testthat::test_that("satlins agrees with the reference on a grid of random matrices, with ties, Inf and NaN", {

  set.seed(1)

  for (n in c(1, 2, 7, 50)) {

    x = matrix(round(stats::rnorm(n * 3, sd = 2), 1), nrow = n)      # rounding gives ties and exact -1 / 1

    x[sample(length(x), 1)] = 1
    x[sample(length(x), 1)] = -1

    res = satlins(x)

    testthat::expect_identical(res, satlins_ref_F1(x))
    testthat::expect_true(all(res >= -1 & res <= 1))
  }

  x = matrix(c(Inf, -Inf, NaN, NA, 3, -3), nrow = 2)

  res = satlins(x)

  testthat::expect_identical(res[c(1, 2, 5, 6)], c(1, -1, 1, -1))
  testthat::expect_true(all(is.na(res[3:4])))                        # NaN / NA stay missing, as in the reference
  testthat::expect_identical(is.na(res), is.na(satlins_ref_F1(x)))
})


testthat::test_that("elm_train and elm_predict with 'satlins' match a base-R computation of the hidden layer", {

  data(Boston, package = "KernelKnn", envir = environment())

  B = as.matrix(Boston)
  dimnames(B) = NULL

  x = B[, -ncol(B)]
  y = matrix(B[, ncol(B)], ncol = 1)

  fit = elm_train(x, y, nhid = 20, actfun = "satlins", init_weights = "normal_gaussian", bias = TRUE, seed = 1)

  tmp = fit$inpweight %*% t(x) + as.vector(fit$biashid)

  testthat::expect_true(any(tmp >= 1) && any(tmp <= -1))              # both clamps are needed here

  H = t(satlins_ref_F1(tmp))

  testthat::expect_equal(fit$fitted_values, H %*% fit$outweight, tolerance = 1e-8)
  testthat::expect_equal(elm_predict(fit, x), H %*% fit$outweight, tolerance = 1e-8)
})


testthat::test_that("satlins and elm_train give the same results with 1 and several threads", {

  testthat::skip_if_not_installed("RhpcBLASctl")

  data(Boston, package = "KernelKnn", envir = environment())

  B = as.matrix(Boston)
  dimnames(B) = NULL

  set.seed(2)
  big = matrix(stats::rnorm(2e4, sd = 3), nrow = 200)

  old_omp = RhpcBLASctl::omp_get_max_threads()
  old_blas = RhpcBLASctl::blas_get_num_procs()
  on.exit(RhpcBLASctl::omp_set_num_threads(old_omp), add = TRUE)
  on.exit(RhpcBLASctl::blas_set_num_threads(old_blas), add = TRUE)

  run = function(threads) {
    RhpcBLASctl::omp_set_num_threads(threads)
    RhpcBLASctl::blas_set_num_threads(threads)
    list(s = satlins(big),
         f = elm_train(B[, -14], matrix(B[, 14], ncol = 1), nhid = 20, actfun = "satlins", bias = TRUE, seed = 1)$fitted_values)
  }

  r1 = run(1)
  r2 = run(2)                                                        # CRAN allows at most 2 cores during checks

  testthat::expect_identical(r1$s, r2$s)
  testthat::expect_equal(r1$f, r2$f, tolerance = 1e-8)
})
