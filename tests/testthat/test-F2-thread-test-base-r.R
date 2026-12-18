# the tribas tests must run with the packages the cycle's base already declares (base R, testthat,
# KernelKnn, Rcpp); the 1-thread vs several-threads check therefore sets the thread counts through
# environment variables of a fresh R process, which loads the same compiled code with dyn.load()

base_pkgs_F2 = c("base", "compiler", "datasets", "graphics", "grDevices", "grid", "methods", "parallel",
                 "splines", "stats", "stats4", "tcltk", "tools", "utils")


used_pkgs_F2 = function(file) {

  pd = utils::getParseData(parse(file, keep.source = TRUE))

  out = pd$text[pd$token == "SYMBOL_PACKAGE"]                               # pkg::fun and pkg:::fun

  calls = c("library", "require", "requireNamespace", "loadNamespace", "skip_if_not_installed")

  idx = which(pd$token == "SYMBOL_FUNCTION_CALL" & pd$text %in% calls)

  for (i in idx) {                                                           # first argument of these calls
    call_expr = pd$parent[pd$id == pd$parent[i]]
    args = pd[pd$parent == call_expr & pd$token == "expr", ]
    if (nrow(args) < 2) next
    first = pd[pd$parent == args$id[2], ]
    first = first[first$token %in% c("STR_CONST", "SYMBOL"), ]
    if (nrow(first) > 0) out = c(out, gsub("^[\"']|[\"']$", "", first$text[1]))
  }

  unique(out)
}


testthat::test_that("the tribas test files use only base R, testthat, KernelKnn and Rcpp", {

  files = list.files(testthat::test_path(), pattern = "^test-F2-.*\\.[rR]$", full.names = TRUE)

  testthat::expect_true(length(files) >= 2)

  used = unique(unlist(lapply(files, used_pkgs_F2)))

  testthat::expect_identical(setdiff(used, c(base_pkgs_F2, "testthat", "KernelKnn", "Rcpp", "elmNNRcpp")), character(0))
})


run_threads_F2 = function(threads, input_file) {

  dll = getLoadedDLLs()[["elmNNRcpp"]][["path"]]

  script = tempfile(fileext = ".R")
  out_file = tempfile(fileext = ".rds")
  on.exit(unlink(c(script, out_file)), add = TRUE)

  writeLines(c("invisible(loadNamespace('Rcpp'))",                          # Rcpp is in Imports; its C callables are needed
               sprintf("dyn.load('%s')", normalizePath(dll, winslash = "/")),
               sprintf("inp = readRDS('%s')", normalizePath(input_file, winslash = "/")),
               "t = .Call('_elmNNRcpp_tribas', inp$big, PACKAGE = 'elmNNRcpp')",
               "f = .Call('_elmNNRcpp_elm_train_rcpp', inp$x, inp$y, 20L, 'tribas', 'normal_gaussian', TRUE, 0.01, 0.0, 1L, FALSE, PACKAGE = 'elmNNRcpp')",
               sprintf("saveRDS(list(t = t, f = f$fitted_values), '%s')", normalizePath(out_file, winslash = "/", mustWork = FALSE))),
             script)

  n = as.character(threads)

  env = c(OMP_NUM_THREADS = n, OMP_THREAD_LIMIT = n, OPENBLAS_NUM_THREADS = n, MKL_NUM_THREADS = n,
          BLIS_NUM_THREADS = n, GOTO_NUM_THREADS = n, VECLIB_MAXIMUM_THREADS = n)

  old = Sys.getenv(names(env), unset = NA, names = TRUE)        # on Windows system2(env = ) does not work for Rscript,
  on.exit({                                                     # so the child inherits them from this process
    if (any(!is.na(old))) do.call(Sys.setenv, as.list(old[!is.na(old)]))
    if (any(is.na(old))) Sys.unsetenv(names(old)[is.na(old)])
  }, add = TRUE)
  do.call(Sys.setenv, as.list(env))

  out = suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", shQuote(script)),
                                 stdout = TRUE, stderr = TRUE))
  status = attr(out, "status")
  if (is.null(status)) status = 0L

  testthat::expect_identical(as.integer(status), 0L, info = paste(out, collapse = "\n"))

  readRDS(out_file)
}


testthat::test_that("tribas and elm_train give the same results with 1 and 2 threads", {

  data(Boston, package = "KernelKnn", envir = environment())

  B = as.matrix(Boston)
  dimnames(B) = NULL

  set.seed(2)
  big = matrix(stats::rnorm(2e4, sd = 3), nrow = 200)
  big[sample(length(big), 20)] = rep(c(-1, 1), 10)                   # exact bounds and ties

  input_file = tempfile(fileext = ".rds")
  on.exit(unlink(input_file), add = TRUE)

  saveRDS(list(big = big, x = B[, -14], y = matrix(B[, 14], ncol = 1)), input_file)

  r1 = run_threads_F2(1, input_file)
  r2 = run_threads_F2(2, input_file)                                 # CRAN allows at most 2 threads

  testthat::expect_identical(r1$t, r2$t)
  testthat::expect_identical(r1$t, tribas(big))                      # the same code as in this process
  testthat::expect_equal(r1$f, r2$f, tolerance = 1e-8)
})
