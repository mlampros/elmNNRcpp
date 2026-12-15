# the leaky-relu thread test must also run on Windows and within CRAN's limit of 2 cores:
# - on Windows system2(env = ) only works for commands such as R and make, and Rscript would take the
#   first 'NAME=value' as its script file, so the child's variables must come from the environment
#   of the calling process (Sys.setenv), never from system2(env = );
# - every thread count passed to run_threads_F3() is at most 2, and it still compares 1 with more than 1


parse_F3 = function(file) utils::getParseData(parse(file, keep.source = TRUE))


call_args_F3 = function(pd, fun) {                             # the argument nodes of every call of 'fun'

  idx = which(pd$token == "SYMBOL_FUNCTION_CALL" & pd$text == fun)

  lapply(idx, function(i) {
    call_expr = pd$parent[pd$id == pd$parent[i]]
    pd[pd$parent == call_expr, ]
  })
}


thread_counts_F3 = function(pd) {

  out = numeric(0)

  for (args in call_args_F3(pd, "run_threads_F3")) {
    exprs = args$id[args$token == "expr"][-1]                  # the first expr is the function name
    if (length(exprs) == 0) next
    num = pd[pd$parent == exprs[1] & pd$token == "NUM_CONST", ]
    if (nrow(num) > 0) out = c(out, as.numeric(sub("L$", "", num$text)))
  }

  out
}


testthat::test_that("the helpers find system2(env = ) and the thread counts in a synthetic file", {

  tmp = tempfile(fileext = ".R")
  on.exit(unlink(tmp), add = TRUE)

  writeLines(c("system2('Rscript', 'a.R', env = 'OMP_NUM_THREADS=1')",
               "r1 = run_threads_F3(1, f)", "r4 = run_threads_F3(4, f)"), tmp)

  pd = parse_F3(tmp)

  testthat::expect_true(any(sapply(call_args_F3(pd, "system2"), function(a) any(a$token == "SYMBOL_SUB" & a$text == "env"))))
  testthat::expect_identical(thread_counts_F3(pd), c(1, 4))
})


testthat::test_that("the leaky-relu thread test passes no env = to system2 and uses 1 and at most 2 threads", {

  file = testthat::test_path("test-F3-thread-test-base-r.R")

  testthat::skip_if_not(file.exists(file), "no leaky-relu thread test")

  pd = parse_F3(file)

  sys_calls = call_args_F3(pd, "system2")

  testthat::expect_true(length(sys_calls) > 0)

  for (a in sys_calls) {
    testthat::expect_false(any(a$token == "SYMBOL_SUB" & a$text == "env"))
  }

  n = thread_counts_F3(pd)

  testthat::expect_true(length(n) > 0)
  testthat::expect_true(all(n <= 2))
  testthat::expect_true(1 %in% n && any(n > 1))
})
