# the satlins thread test must stay within CRAN's limit of 2 cores during R CMD check:
# every thread count it sets (directly or through its run() helper) is at most 2, and it still
# compares 1 thread with more than 1


thread_counts_F1 = function(file) {

  pd = utils::getParseData(parse(file, keep.source = TRUE))

  calls = c("omp_set_num_threads", "blas_set_num_threads", "run")

  idx = which(pd$token == "SYMBOL_FUNCTION_CALL" & pd$text %in% calls)

  out = numeric(0)

  for (i in idx) {                                              # numeric constants among the arguments of these calls
    call_expr = pd$parent[pd$id == pd$parent[i]]
    args = pd[pd$parent == call_expr & pd$token == "expr", ]
    if (nrow(args) < 2) next
    for (a in args$id[-1]) {
      num = pd[pd$parent == a & pd$token == "NUM_CONST", ]
      if (nrow(num) > 0) out = c(out, as.numeric(sub("L$", "", num$text)))
    }
  }

  out
}


testthat::test_that("the satlins thread test sets at most 2 threads and compares 1 with more than 1", {

  file = testthat::test_path("test-F1-satlins-clipping.R")

  testthat::skip_if_not(file.exists(file), "no satlins thread test")

  n = thread_counts_F1(file)

  testthat::expect_true(length(n) > 0)
  testthat::expect_true(all(n <= 2))
  testthat::expect_true(1 %in% n && any(n > 1))
})
