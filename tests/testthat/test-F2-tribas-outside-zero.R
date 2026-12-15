# tribas is 1 - |x| on [-1, 1] and 0 outside
# reference: the archived elmNN package, inst/elmNN/R/tribas.R

tribas_ref_F2 = function(x) {
  y = ifelse(x >= -1 & x <= 1, 1 - abs(x), 0)
  dim(y) = dim(x)
  y
}


testthat::test_that("tribas sets values below -1 and above 1 to 0", {

  x = matrix(c(2, -2, 0.5), nrow = 1)

  testthat::expect_identical(tribas(x), matrix(c(0, 0, 0.5), nrow = 1))
})


testthat::test_that("tribas matches the reference below, at and above every bound", {

  # x < -1, x = -1, -1 < x < 0, x = 0, 0 < x < 1, x = 1, x > 1 (and values just next to the bounds)
  vals = c(-1e10, -2, -1 - 1e-12, -1, -1 + 1e-12, -0.5, 0, 0.5, 1 - 1e-12, 1, 1 + 1e-12, 2, 1e10)

  x = matrix(vals, nrow = 1)

  res = tribas(x)

  testthat::expect_identical(res, tribas_ref_F2(x))
  testthat::expect_identical(as.vector(res), c(0, 0, 0, 0, 1 - (1 - 1e-12), 0.5, 1, 0.5, 1 - (1 - 1e-12), 0, 0, 0, 0))

  # each value alone (only one region present) gives the same values
  for (i in seq_along(vals)) {
    testthat::expect_identical(tribas(matrix(vals[i])), tribas_ref_F2(matrix(vals[i])))
  }
})


testthat::test_that("tribas agrees with the reference on a grid of random matrices, with ties, Inf and NaN", {

  set.seed(1)

  for (n in c(1, 2, 7, 50)) {

    x = matrix(round(stats::rnorm(n * 3, sd = 2), 1), nrow = n)      # rounding gives ties and exact -1 / 0 / 1

    x[sample(length(x), 1)] = 1
    x[sample(length(x), 1)] = -1

    res = tribas(x)

    testthat::expect_identical(res, tribas_ref_F2(x))
    testthat::expect_true(all(res >= 0 & res <= 1))
  }

  x = matrix(c(Inf, -Inf, NaN, NA, 3, -3), nrow = 2)

  res = tribas(x)

  testthat::expect_identical(res[c(1, 2, 5, 6)], c(0, 0, 0, 0))
  testthat::expect_true(all(is.na(res[3:4])))                        # NaN / NA stay missing, as in the reference
  testthat::expect_identical(is.na(res), is.na(tribas_ref_F2(x)))
})


testthat::test_that("elm_train and elm_predict with 'tribas' match a base-R computation of the hidden layer", {

  data(Boston, package = "KernelKnn", envir = environment())

  B = as.matrix(Boston)
  dimnames(B) = NULL

  x = B[, -ncol(B)]
  y = matrix(B[, ncol(B)], ncol = 1)

  fit = elm_train(x, y, nhid = 20, actfun = "tribas", init_weights = "normal_gaussian", bias = TRUE, seed = 1)

  tmp = fit$inpweight %*% t(x) + as.vector(fit$biashid)

  testthat::expect_true(any(tmp > 1) && any(tmp < -1))                # both outside regions occur here

  H = t(tribas_ref_F2(tmp))

  testthat::expect_equal(fit$fitted_values, H %*% fit$outweight, tolerance = 1e-8)
  testthat::expect_equal(elm_predict(fit, x), H %*% fit$outweight, tolerance = 1e-8)
})


testthat::test_that("tribas and elm_train give the same results with 1 and several threads", {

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
    list(t = tribas(big),
         f = elm_train(B[, -14], matrix(B[, 14], ncol = 1), nhid = 20, actfun = "tribas", bias = TRUE, seed = 1)$fitted_values)
  }

  r1 = run(1)
  r4 = run(4)

  testthat::expect_identical(r1$t, r4$t)
  testthat::expect_equal(r1$f, r4$f, tolerance = 1e-8)
})
